(ns codecloud.vscode.api.terminals
  "VS Code's terminals and the shells they run, with shell integration
  where VS Code offers it."
  (:require [clojure.string :as string]
            [codecloud.vscode.api :as api]
            ["path" :as path]))

(defn show-terminal!
  "Shows `terminal` in VS Code's panel, leaving the focus where it is."
  [^js terminal]
  (.show terminal true))

(defn run-in-terminal!
  "Opens a terminal called `terminal-name` in `directory`, shows it, and
  runs each of `command-lines` in turn."
  [terminal-name directory command-lines]
  (let [^js terminal (.createTerminal (.-window api/vscode) #js {:name terminal-name :cwd directory})]
    (.show terminal)
    (doseq [line command-lines]
      (.sendText terminal line true))
    terminal))

(defn default-shell-name
  "The name of the shell VS Code's terminals start, such as bash, or nil."
  []
  (some-> (.. api/vscode -env -shell) path/basename (string/replace #"(?i)\.exe$" "") not-empty))

(defn default-shell
  "The path of the shell VS Code's terminals start, or nil."
  []
  (not-empty (.. api/vscode -env -shell)))

(defn create-terminal
  "Opens a terminal called `terminal-name` in `directory`, leaving VS
  Code's terminal panel as it is."
  [terminal-name directory]
  (.createTerminal (.-window api/vscode) #js {:name terminal-name :cwd directory}))

(defn open-terminals []
  (vec (array-seq (or (.. api/vscode -window -terminals) #js []))))

(defn terminal-name [^js terminal]
  (.-name terminal))

(defn pseudo-terminal?
  "True for a terminal an extension draws itself, such as Calva's output
  terminal, with no shell behind it to run commands."
  [^js terminal]
  (some? (some-> terminal .-creationOptions .-pty)))

(defn shell-integration-supported?
  "True when this VS Code reports what runs in its terminals, which it
  does from 1.93."
  []
  (boolean (.. api/vscode -window -onDidStartTerminalShellExecution)))

(defn shell-integrated?
  "True when VS Code's shell integration is active in `terminal`."
  [^js terminal]
  (some? (.-shellIntegration terminal)))

(defn terminal-cwd
  "The working directory shell integration reports for `terminal`, or nil."
  [^js terminal]
  (some-> terminal .-shellIntegration .-cwd .-fsPath))

(defn execute-in-terminal!
  "Runs `command` through `terminal`'s shell integration, returning the
  execution."
  [^js terminal command]
  (.executeCommand (.-shellIntegration terminal) command))

(defn send-to-terminal! [^js terminal text enter?]
  (.sendText terminal text enter?))

(defn dispose-terminal! [^js terminal]
  (.dispose terminal))

(defn execution-command
  "The command line an execution runs, as the shell reported it."
  [^js execution]
  (some-> execution .-commandLine .-value))

(defn read-execution!
  "Calls `on-data` with each chunk of raw output `execution` writes, then
  `on-end` once it writes no more."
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
  "Calls `handler` with the terminal and the execution whenever a command
  starts in a terminal with shell integration. Returns a disposable, or
  nil when this VS Code cannot report it."
  [handler]
  (when (shell-integration-supported?)
    (.onDidStartTerminalShellExecution (.-window api/vscode) (fn [^js event] (handler (.-terminal event) (.-execution event))))))

(defn on-shell-execution-end!
  "Calls `handler` with the terminal, the execution, and its exit code
  whenever a command ends. Returns a disposable, or nil."
  [handler]
  (when (shell-integration-supported?)
    (.onDidEndTerminalShellExecution (.-window api/vscode)
                                     (fn [^js event] (handler (.-terminal event) (.-execution event) (.-exitCode event))))))

(defn on-shell-integration-change!
  "Calls `handler` with a terminal whose shell integration began or
  changed. Returns a disposable, or nil."
  [handler]
  (when-let [subscribe (.. api/vscode -window -onDidChangeTerminalShellIntegration)]
    (.call subscribe (.-window api/vscode) (fn [^js event] (handler (.-terminal event))))))

(defn on-terminal-close! [handler]
  (.onDidCloseTerminal (.-window api/vscode) handler))
