(ns codecloud.agents.launch
  "Recognizes command lines that start an agent, as claude and not claude
  mcp list, and builds the one that starts Claude Code with the hub."
  (:require [clojure.string :as string]))

(def ^:private agent-programs
  "{program name}, the name being what the hub calls the agent."
  {"claude" "Claude Code"
   "codex" "Codex"
   "opencode" "opencode"
   "gemini" "Gemini CLI"})

(def ^:private managing-words
  "First arguments that manage the agent or print something."
  #{"mcp" "config" "doctor" "update" "upgrade" "install" "uninstall" "setup-token" "migrate-installer" "plugin"
    "plugins" "auth" "login" "logout" "completion" "help" "version" "--help" "-h" "--version" "-v" "-V"})

(defn- program-name
  "Without quotes, folder, or a Windows extension."
  [word]
  (-> word
      (string/replace #"^[\"']+|[\"']+$" "")
      (string/split #"[/\\]")
      last
      (or "")
      (string/replace #"(?i)\.(exe|cmd|bat|ps1)$" "")
      string/lower-case))

(defn launched-agent
  "What the hub will call the agent, or nil when the command starts none."
  [command-line]
  (let [words (remove string/blank? (string/split (string/trim (or command-line "")) #"\s+"))
        words (if (= "&" (first words)) (rest words) words)]
    (when-let [agent-name (some-> (first words) program-name agent-programs)]
      (when-not (contains? managing-words (second words))
        agent-name))))

;; Starting Claude Code

(defn hub-config
  "The file for Claude Code's --mcp-config."
  [server-name url token]
  {"mcpServers" {server-name {"type" "http"
                              "url" url
                              "headers" {"Authorization" (str "Bearer " token)}}}})

(defn- shell-family [shell-file]
  (case (program-name (str shell-file))
    ("pwsh" "powershell") :powershell
    "cmd" :cmd
    :posix))

(defn- quoted
  "As one word, with nothing in it for the shell to act on. PowerShell takes
  curly quotes for straight ones."
  [family text]
  (case family
    :cmd (str "\"" (string/replace text "\"" "'") "\"")
    :powershell (str "'" (string/replace text #"['\u2018\u2019\u201a\u201b]" #(str % %)) "'")
    :posix (str "'" (string/replace text "'" "'\\''") "'")))

(defn agent-command
  "`hub-config-file` is nil when no hub serves. `prompt` is Claude Code's
  first message, if any, and comes before the option, which would take it
  for another file."
  [{:keys [claude-command shell-file hub-config-file prompt]}]
  (let [family (shell-family shell-file)
        program (cond
                  (not (string/includes? claude-command " ")) claude-command
                  (= :powershell family) (str "& \"" claude-command "\"")
                  :else (str "\"" claude-command "\""))]
    (cond-> program
      ;; Older PowerShells drop double quotes on the way to a program.
      prompt (str " " (quoted family (cond-> prompt (= :powershell family) (string/replace "\"" "'"))))
      hub-config-file (str " --mcp-config " (quoted family hub-config-file)))))

;; Lines typed into a terminal

(def empty-typing
  "What `typed` starts from."
  {:line "" :known? true})

(defn- char-code [character]
  #?(:clj (int character) :cljs (.charCodeAt character 0)))

(defn- escape-length [text index]
  (let [following (get text (inc index))]
    (case following
      \[ (let [end (some #(when (<= 64 (char-code (get text %)) 126) %) (range (+ index 2) (count text)))]
           (if end (inc (- end index)) (- (count text) index)))
      \O (min 3 (- (count text) index))
      nil 1
      2)))

(defn typed
  "{:typing :lines}, :lines being the command lines Enter ended. One edited
  by arrows, history, or Tab can't be known, and gives none."
  [typing data]
  (let [text (str data)
        length (count text)]
    (loop [index 0
           line (:line typing)
           known? (:known? typing)
           lines []]
      (if (>= index length)
        {:typing {:line line :known? known?} :lines lines}
        (let [character (get text index)
              code (char-code character)]
          (cond
            (contains? #{\return \newline} character)
            (recur (inc index) "" true (if (and known? (not (string/blank? line))) (conj lines line) lines))

            (= 27 code)
            (let [sequence-length (escape-length text index)
                  escape-text (subs text index (min length (+ index sequence-length)))
                  pasting? (contains? #{"\u001b[200~" "\u001b[201~"} escape-text)]
              (recur (+ index sequence-length) line (and known? pasting?) lines))

            (contains? #{8 127} code) (recur (inc index) (subs line 0 (max 0 (dec (count line)))) known? lines)
            (contains? #{3 21} code) (recur (inc index) "" true lines)
            (< code 32) (recur (inc index) line false lines)
            :else (recur (inc index) (str line character) known? lines)))))))
