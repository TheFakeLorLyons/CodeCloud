(ns codecloud.agents.launch-test
  (:require [clojure.test :refer [deftest is]]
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
  "The command lines `chunks` of keys end, read one chunk after another."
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
