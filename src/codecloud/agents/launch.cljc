(ns codecloud.agents.launch
  "Recognizes command lines that start an agent, such as `claude`, apart
  from those managing one, such as `claude mcp list`, and rebuilds command
  lines from the keys typed into a terminal."
  (:require [clojure.string :as string]))

(def ^:private agent-programs
  "Programs that start an agent, by the name a terminal runs them under,
  with the name the hub gives the agent once it connects."
  {"claude" "Claude Code"
   "codex" "Codex"
   "opencode" "opencode"
   "gemini" "Gemini CLI"})

(def ^:private managing-words
  "First arguments that run one of a program's own commands, which manage
  the agent or print help or a version, rather than start an agent."
  #{"mcp" "config" "doctor" "update" "upgrade" "install" "uninstall" "setup-token" "migrate-installer" "plugin"
    "plugins" "auth" "login" "logout" "completion" "help" "version" "--help" "-h" "--version" "-v" "-V"})

(defn- program-name
  "The program a command's first word runs, without quotes, its folder,
  or a Windows extension, in lower case."
  [word]
  (-> word
      (string/replace #"^[\"']+|[\"']+$" "")
      (string/split #"[/\\]")
      last
      (or "")
      (string/replace #"(?i)\.(exe|cmd|bat|ps1)$" "")
      string/lower-case))

(defn launched-agent
  "The name the hub gives the agent `command-line` starts once it
  connects, or nil when the command starts no agent. PowerShell's call
  operator before the program counts as no word."
  [command-line]
  (let [words (remove string/blank? (string/split (string/trim (or command-line "")) #"\s+"))
        words (if (= "&" (first words)) (rest words) words)]
    (when-let [agent-name (some-> (first words) program-name agent-programs)]
      (when-not (contains? managing-words (second words))
        agent-name))))

;; Lines typed into a terminal

(def empty-typing
  "What `typed` keeps before any key: an empty line, known so far."
  {:line "" :known? true})

(defn- char-code [character]
  #?(:clj (int character) :cljs (.charCodeAt character 0)))

(defn- escape-length
  "How many characters the escape sequence at `index` of `text` takes: a
  control sequence runs to its final character, a sequence led by O
  takes one more, and any other escape one."
  [text index]
  (let [following (get text (inc index))]
    (case following
      \[ (let [end (some #(when (<= 64 (char-code (get text %)) 126) %) (range (+ index 2) (count text)))]
           (if end (inc (- end index)) (- (count text) index)))
      \O (min 3 (- (count text) index))
      nil 1
      2)))

(defn typed
  "Reads `data`, keys sent to a terminal, after what `typing` kept, as
  {:typing :lines}, :lines the command lines Enter ended. A line edited by
  arrows, history, or Tab ends as no line."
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
