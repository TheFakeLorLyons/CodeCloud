(ns codecloud.vscode.session.common
  "What every part of a session shares."
  (:require [codecloud.io.files :as files]
            [codecloud.io.task :as task]
            [codecloud.protocol :as protocol]
            [codecloud.vscode.api :as api]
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

(defn window-open?
  "It may have closed while what it shows was read."
  [{:keys [state]} window-id]
  (some? (get-in @state [:windows window-id :window])))

(defn post-window!
  "What a window shows, numbered, so the view shows each change once."
  [{:keys [state] :as session} window-id fields]
  (when (window-open? session window-id)
    (let [version (get-in (swap! state update-in [:windows window-id :version] (fnil inc 0)) [:windows window-id :version])]
      (post! session (protocol/message :host/window (assoc fields :id window-id :version version))))))

(defn follow-window!
  "`watcher` keeps the window current. Lets go of the one before it."
  [{:keys [state] :as session} window-id watcher]
  (if (window-open? session window-id)
    (do (api/dispose! [(get-in @state [:windows window-id :watcher])])
        (swap! state assoc-in [:windows window-id :watcher] watcher))
    (api/dispose! [watcher])))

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

(defn once-read
  "A task of the session's :configuration or :working-snapshot, which
  waits for the first reading, up to a while."
  [{:keys [state]} state-key]
  (let [patience-milliseconds 60000]
    (if-let [found (state-key @state)]
      (task/resolved found)
      (js/Promise.
       (fn [fulfill reject]
         (let [watch-key (gensym "once-read")
               timer (js/setTimeout (fn []
                                      (remove-watch state watch-key)
                                      (reject (js/Error. "The cloud is still reading the codebase. Ask again in a moment.")))
                                    patience-milliseconds)]
           (add-watch state watch-key
                      (fn [_key _reference _previous current]
                        (when-let [found (state-key current)]
                          (js/clearTimeout timer)
                          (remove-watch state watch-key)
                          (fulfill found))))))))))

(defn in-turn!
  "A task of `action`, which returns one. Edits reach the document in the
  order they were made."
  [{:keys [state] :as session} action]
  (:edit-turn (swap! state update :edit-turn
                     (fn [previous] (-> (or previous (task/resolved nil))
                                        (task/then (fn [_] (action)))
                                        (task/recover (fn [error] (log! session (str "An edit or a step of a tour failed: " (task/error-text error))))))))))

(defn soon-in-turn!
  "As in-turn!, once `milliseconds` pass without another call for
  `timer-key`."
  [session timer-key milliseconds action]
  (debounce! session timer-key milliseconds #(in-turn! session action)))
