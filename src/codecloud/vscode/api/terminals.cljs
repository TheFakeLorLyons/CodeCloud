(ns codecloud.vscode.api.terminals
  "VS Code's terminals, with shell integration where there is any."
  (:require [clojure.string :as string]
            [codecloud.vscode.api :as api]
            ["path" :as path]))

(defn show-terminal!
  "Without taking the focus."
  [^js terminal]
  (.show terminal true))

(defn run-in-terminal! [terminal-name directory command-lines]
  (let [^js terminal (.createTerminal (.-window api/vscode) #js {:name terminal-name :cwd directory})]
    (.show terminal)
    (doseq [line command-lines]
      (.sendText terminal line true))
    terminal))

(defn default-shell-name []
  (some-> (.. api/vscode -env -shell) path/basename (string/replace #"(?i)\.exe$" "") not-empty))

(defn default-shell []
  (not-empty (.. api/vscode -env -shell)))

(defn create-terminal
  "Doesn't show it."
  [terminal-name directory]
  (.createTerminal (.-window api/vscode) #js {:name terminal-name :cwd directory}))

(defn open-terminals []
  (vec (array-seq (or (.. api/vscode -window -terminals) #js []))))

(defn terminal-name [^js terminal]
  (.-name terminal))

(defn pseudo-terminal?
  "One an extension draws, such as Calva's output, with no shell behind it."
  [^js terminal]
  (some? (some-> terminal .-creationOptions .-pty)))

(defn shell-integration-supported?
  "Since VS Code 1.93."
  []
  (boolean (.. api/vscode -window -onDidStartTerminalShellExecution)))

(defn shell-integrated? [^js terminal]
  (some? (.-shellIntegration terminal)))

(defn terminal-cwd
  "From shell integration, or nil."
  [^js terminal]
  (some-> terminal .-shellIntegration .-cwd .-fsPath))

(defn execute-in-terminal!
  "Returns the execution."
  [^js terminal command]
  (.executeCommand (.-shellIntegration terminal) command))

(defn send-to-terminal! [^js terminal text enter?]
  (.sendText terminal text enter?))

(defn dispose-terminal! [^js terminal]
  (.dispose terminal))

(defn execution-command [^js execution]
  (some-> execution .-commandLine .-value))

(defn read-execution!
  "`on-data` takes raw output."
  [^js execution on-data on-end]
  (let [^js stream (.read execution)
        ^js iterator (.call (aget stream js/Symbol.asyncIterator) stream)]
    (letfn [(pump []
              (-> (.next iterator)
                  (.then (fn [^js step]
                           (if (.-done step)
                             (on-end)
                             (do (on-data (.-value step))
                                 (pump)))))
                  (.catch (fn [_error] (on-end)))))]
      (pump))))

(defn on-shell-execution-start!
  "`handler` takes the terminal and the execution. nil when VS Code can't
  report it."
  [handler]
  (when (shell-integration-supported?)
    (.onDidStartTerminalShellExecution (.-window api/vscode) (fn [^js event] (handler (.-terminal event) (.-execution event))))))

(defn on-shell-execution-end!
  "`handler` takes the terminal, the execution, and the exit code. nil when
  VS Code can't report it."
  [handler]
  (when (shell-integration-supported?)
    (.onDidEndTerminalShellExecution (.-window api/vscode)
                                     (fn [^js event] (handler (.-terminal event) (.-execution event) (.-exitCode event))))))

(defn on-shell-integration-change!
  "`handler` takes the terminal. nil when VS Code can't report it."
  [handler]
  (when-let [subscribe (.. api/vscode -window -onDidChangeTerminalShellIntegration)]
    (.call subscribe (.-window api/vscode) (fn [^js event] (handler (.-terminal event))))))

(defn on-terminal-close! [handler]
  (.onDidCloseTerminal (.-window api/vscode) handler))
