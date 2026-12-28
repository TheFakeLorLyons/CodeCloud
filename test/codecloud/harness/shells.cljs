(ns codecloud.harness.shells
  "Stand-ins for shells. With shells=terminal, one echoes keys, answers a
  few commands, and draws a menu for the arrow keys, as a full-screen
  program does. Else it runs nothing."
  (:require [clojure.string :as string]
            [codecloud.harness.common :as common]))

(defonce ^:private terminals (atom {}))

(def ^:private terminal-prompt
  "\u001b[1;32mharness\u001b[0m:\u001b[1;34m~/orchard\u001b[0m$ ")

(def ^:private menu-choices
  ["Yes, I trust this folder" "No, exit"])

(defn- write-terminal! [deliver! tab data]
  (common/later! deliver! 10 {:type :host/pty-output :tab tab :data data}))

(defn- menu-lines [chosen]
  (apply str (map-indexed (fn [index choice]
                            (str "\u001b[2K"
                                 (if (= index chosen)
                                   (str "\u001b[36m\u276f " (inc index) ". " choice "\u001b[0m")
                                   (str "  " (inc index) ". " choice))
                                 "\r\n"))
                          menu-choices)))

(defn- run-in-terminal! [deliver! tab line]
  (let [command (string/trim line)]
    (case command
      "" (write-terminal! deliver! tab terminal-prompt)
      "colors" (write-terminal! deliver! tab (str (apply str (for [code (range 30 38)] (str "\u001b[" code "m\u2588\u2588 ")))
                                                  "\u001b[0m\r\n"
                                                  (apply str (for [code (range 90 98)] (str "\u001b[" code "m\u2588\u2588 ")))
                                                  "\u001b[0m\r\n" terminal-prompt))
      ("menu" "claude") (do (swap! terminals assoc-in [tab :menu] 0)
                            (when (= "claude" command)
                              (common/later! deliver! 20 {:type :host/agent-launched :agent "Claude Code" :tab tab :terminal "bash" :at (js/Date.now)}))
                            (write-terminal! deliver! tab (str "\u001b[1;38;5;174mClaude Code\u001b[0m \u001b[2m(harness stand-in)\u001b[0m\r\n"
                                                               "Do you trust the files in this folder?\r\n"
                                                               (menu-lines 0))))
      (write-terminal! deliver! tab (str "harness: " command ": command not found\r\n" terminal-prompt)))))

(defn- type-into-terminal!
  "Arrow keys move through the menu."
  [deliver! tab data]
  (let [{:keys [line menu]} (get @terminals tab)]
    (cond
      (and menu (contains? #{"\u001b[A" "\u001b[B"} data))
      (let [chosen (mod ((if (= "\u001b[A" data) dec inc) menu) (count menu-choices))]
        (swap! terminals assoc-in [tab :menu] chosen)
        (write-terminal! deliver! tab (str "\u001b[" (count menu-choices) "A\r" (menu-lines chosen))))

      (and menu (= "\r" data))
      (do (swap! terminals update tab dissoc :menu)
          (write-terminal! deliver! tab (str "Chose: " (nth menu-choices menu) "\r\n" terminal-prompt)))

      menu nil

      (= "\r" data) (do (swap! terminals assoc-in [tab :line] "")
                        (write-terminal! deliver! tab "\r\n")
                        (run-in-terminal! deliver! tab line))
      (= "\u0003" data) (do (swap! terminals assoc-in [tab :line] "")
                            (write-terminal! deliver! tab (str "^C\r\n" terminal-prompt)))
      (= "\u007f" data) (when (seq line)
                          (swap! terminals assoc-in [tab :line] (subs line 0 (dec (count line))))
                          (write-terminal! deliver! tab "\b \b"))
      (string/starts-with? data "\u001b") nil
      :else (do (swap! terminals update-in [tab :line] str data)
                (write-terminal! deliver! tab data)))))

(defmethod common/answer! :view/pty-input [_bundle {:keys [tab data]} deliver!]
  (type-into-terminal! deliver! tab data))

(defmethod common/answer! :view/pty-resize [_bundle {:keys [tab columns rows]} _deliver!]
  (swap! terminals update tab assoc :columns columns :rows rows))

(defmethod common/answer! :view/pty-ack [_bundle _message _deliver!]
  nil)

(defmethod common/answer! :view/shell-open [_bundle {:keys [tab terminal start-agent?]} deliver!]
  (if (and (nil? terminal) (= "terminal" (common/query-parameter "shells")))
    (do (swap! terminals assoc tab {:line ""})
        (common/later! deliver! 120 {:type :host/shell-status :tab tab :status :ready :terminal? true :label "bash"
                                     :cwd "/home/harness/orchard"})
        (write-terminal! deliver! tab (str "\u001b[2mHarness terminal\u001b[0m\r\n" terminal-prompt))
        (when start-agent?
          (common/later! deliver! 200 {:type :host/pty-output :tab tab :data "claude"})
          (js/setTimeout #(type-into-terminal! deliver! tab "\r") 220)
          (swap! terminals assoc-in [tab :line] "claude")))
    (common/later! deliver! 150 {:type :host/shell-status :tab tab :status :ready :label (if terminal "zsh" "bash")
                                 :cwd "/home/harness/orchard" :message (str "Harness shell " (if terminal "attached" "opened") ".")})))

(defonce ^:private reading-command (atom nil))

(defmethod common/answer! :view/shell-run [_bundle {:keys [tab id command]} deliver!]
  (if (string/starts-with? command "read")
    ;; A command that reads a line waits for the tab to send one.
    (do (reset! reading-command id)
        (common/later! deliver! 120 {:type :host/shell-output :tab tab :id id :text "name? "}))
    (do (common/later! deliver! 120 {:type :host/shell-output :tab tab :id id
                                     :text (str "harness would run: " command "\n")})
        (common/later! deliver! 240 {:type :host/shell-output :tab tab :id id :done? true :exit-code (if (= "false" command) 1 0)
                                     :cwd "/home/harness/orchard"}))))

(defmethod common/answer! :view/shell-input [_bundle {:keys [tab text]} deliver!]
  (when-let [id @reading-command]
    (reset! reading-command nil)
    ;; A terminal echoes the line typed, then the command answers it.
    (common/later! deliver! 60 {:type :host/shell-output :tab tab :id id :text (str text "\nhello " text "\n")})
    (common/later! deliver! 160 {:type :host/shell-output :tab tab :id id :done? true :exit-code 0 :cwd "/home/harness/orchard"})))

(defmethod common/answer! :view/list-terminals [_bundle _message deliver!]
  (common/later! deliver! 60 {:type :host/terminals :terminals [{:id "terminal-1" :name "zsh"}] :calva? true}))
