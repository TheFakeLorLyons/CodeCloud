(ns codecloud.agents.launch-test
  (:require [clojure.test :refer [deftest is testing]]
            [codecloud.agents.launch :as launch]))

(deftest commands-that-start-agents
  (is (= "Claude Code" (launch/launched-agent "claude")))
  (is (= "Claude Code" (launch/launched-agent "  claude --continue ")))
  (is (= "Claude Code" (launch/launched-agent "claude \"fix the failing test\"")))
  (is (= "Claude Code" (launch/launched-agent "C:\\Users\\lor\\AppData\\Roaming\\npm\\claude.cmd")))
  (is (= "Claude Code" (launch/launched-agent "& claude.exe -c")) "PowerShell's call operator")
  (is (= "Claude Code" (launch/launched-agent "/usr/local/bin/claude")))
  (is (= "Codex" (launch/launched-agent "codex")))
  (is (= "opencode" (launch/launched-agent "opencode")))
  (is (= "Gemini CLI" (launch/launched-agent "gemini -m pro"))))

(deftest commands-that-start-none
  (is (nil? (launch/launched-agent "claude mcp add --transport http codecloud http://127.0.0.1:7000/mcp")))
  (is (nil? (launch/launched-agent "claude mcp list")))
  (is (nil? (launch/launched-agent "claude --version")))
  (is (nil? (launch/launched-agent "codex login")))
  (is (nil? (launch/launched-agent "claudette")))
  (is (nil? (launch/launched-agent "git commit -m claude")))
  (is (nil? (launch/launched-agent "")))
  (is (nil? (launch/launched-agent nil))))

(defn- typed-lines
  "Reads one chunk after another."
  [& chunks]
  (:lines (reduce (fn [{:keys [typing lines]} output]
                    (let [typed-text (launch/typed typing output)]
                      {:typing (:typing typed-text) :lines (into lines (:lines typed-text))}))
                  {:typing launch/empty-typing :lines []}
                  chunks)))

(deftest lines-typed-into-a-terminal
  (is (= ["claude"] (typed-lines "c" "l" "a" "u" "d" "e" "\r")) "keys come one at a time")
  (is (= ["claude --continue"] (typed-lines "claude --contx\u007finue\r")) "Backspace takes a character back")
  (is (= ["ls" "claude"] (typed-lines "ls\rclaude\r")))
  (is (= [] (typed-lines "\u001b[A" "\r")) "a line from the history shows only in the terminal")
  (is (= ["claude"] (typed-lines "cla" "\u001b[D" "\u0015" "claude\r")) "Ctrl+U starts the line afresh")
  (is (= ["claude"] (typed-lines "\u001b[200~claude\u001b[201~" "\r")) "pasted text counts as typed")
  (is (= [] (typed-lines "cl\tx\r")) "Tab completion leaves the line unknown")
  (is (= [] (typed-lines "claude\u0003" "\r")) "Ctrl+C drops the line")
  (is (= [] (typed-lines "   \r")))
  (is (= "Claude Code" (some launch/launched-agent (typed-lines "claude\r")))))

(deftest the-hub-as-claude-code-reads-it
  (is (= {"mcpServers" {"codecloud" {"type" "http"
                                     "url" "http://127.0.0.1:7000/mcp"
                                     "headers" {"Authorization" "Bearer abc123"}}}}
         (launch/hub-config "codecloud" "http://127.0.0.1:7000/mcp" "abc123"))))

(defn- start-command [shell-file claude-command hub-config-file]
  (launch/agent-command {:claude-command claude-command :shell-file shell-file :hub-config-file hub-config-file}))

(deftest claude-code-starts-with-the-hub-in-each-shell
  (testing "a POSIX shell keeps the path literal in single quotes"
    (is (= "claude --mcp-config '/home/lor/.config/Code/hub.json'"
           (start-command "/bin/bash" "claude" "/home/lor/.config/Code/hub.json")))
    (is (= "claude --mcp-config '/home/it'\\''s/hub.json'"
           (start-command "/usr/bin/zsh" "claude" "/home/it's/hub.json"))))
  (testing "PowerShell keeps it literal too, and a quote inside doubles"
    (is (= "claude --mcp-config 'C:\\Users\\Lor Lyons\\hub.json'"
           (start-command "C:\\Windows\\System32\\WindowsPowerShell\\v1.0\\powershell.exe" "claude" "C:\\Users\\Lor Lyons\\hub.json")))
    (is (= "claude --mcp-config 'C:\\Users\\O''Neil\\hub.json'"
           (start-command "pwsh" "claude" "C:\\Users\\O'Neil\\hub.json"))))
  (testing "the command interpreter takes double quotes"
    (is (= "claude --mcp-config \"C:\\Users\\Lor Lyons\\hub.json\""
           (start-command "C:\\Windows\\System32\\cmd.exe" "claude" "C:\\Users\\Lor Lyons\\hub.json")))))

(deftest claude-code-starts-with-a-message
  (let [message "Explain `rm -rf $HOME`, \"b\" & it’s 'c'."
        started (fn [shell-file]
                  (launch/agent-command {:claude-command "claude" :shell-file shell-file :hub-config-file "hub.json" :prompt message}))]
    (is (= "claude 'Explain `rm -rf $HOME`, \"b\" & it’s '\\''c'\\''.' --mcp-config 'hub.json'" (started "/bin/bash")))
    (is (= "claude 'Explain `rm -rf $HOME`, ''b'' & it’’s ''c''.' --mcp-config 'hub.json'" (started "pwsh.exe")))
    (is (= "claude \"Explain `rm -rf $HOME`, 'b' & it’s 'c'.\" --mcp-config \"hub.json\"" (started "cmd.exe")))))

(deftest a-claude-command-path-with-spaces-is-quoted-for-its-shell
  (let [spaced "C:\\Program Files\\nodejs\\claude.cmd"]
    (is (= "& \"C:\\Program Files\\nodejs\\claude.cmd\" --mcp-config 'C:\\hub.json'"
           (start-command "powershell.exe" spaced "C:\\hub.json"))
        "PowerShell needs its call operator before a quoted path")
    (is (= "\"C:\\Program Files\\nodejs\\claude.cmd\" --mcp-config \"C:\\hub.json\""
           (start-command "cmd.exe" spaced "C:\\hub.json")))
    (is (= "\"/opt/my tools/claude\" --mcp-config '/tmp/hub.json'"
           (start-command "/bin/sh" "/opt/my tools/claude" "/tmp/hub.json")))))

(deftest claude-code-starts-without-the-hub-when-none-serves
  (is (= "claude" (start-command "/bin/bash" "claude" nil)))
  (is (= "& \"C:\\Program Files\\claude.exe\"" (start-command "pwsh.exe" "C:\\Program Files\\claude.exe" nil))))

(deftest the-command-that-starts-claude-code-reads-as-claude-code
  (is (= "Claude Code" (launch/launched-agent (start-command "/bin/bash" "claude" "/tmp/hub.json")))))
