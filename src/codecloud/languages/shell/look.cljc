(ns codecloud.languages.shell.look
  "How shell scripts are known and colored."
  (:require [clojure.string :as string]
            [codecloud.languages.lexicons :refer [brackets heredoc-body spacing word-set]]
            [codecloud.languages.shell.names :as names]))

(def ^:private shell-reserved
  (word-set "if then else elif fi case esac for select while until do done in function time coproc"))

(def ^:private shell-builtins
  (word-set "echo cd export local readonly declare typeset unset source alias set shift return exit
             eval exec trap wait read printf test let shopt pushd popd getopts command builtin"))

(defn- shell-word-kind
  "() after a word, or function before it, names a function."
  [word previous line end]
  (let [[previous-kind previous-text] previous]
    (cond
      (contains? #{"true" "false"} word) :constant
      (and (= :special previous-kind) (= "function" previous-text)) :definition
      (and (re-find #"^\s*\(\s*\)" (subs line end)) (not (string/ends-with? word "="))) :definition
      (contains? shell-reserved word) :special
      (contains? shell-builtins word) :keyword
      :else :text)))

(declare shell-in-substitution)

(def ^:private shell-variables
  "With another inside too, as ${path#\"${root}\"/}."
  [[:reader #"^\$\{(?:\\.|[^{}\\]|\$?\{(?:\\.|[^{}\\])*\})*\}"]
   [:reader #"^\$\{[^}]*\}"]
   [:reader #"^\$[A-Za-z_][A-Za-z0-9_]*"]
   [:reader #"^\$[#?$!@*0-9-]"]])

(def ^:private command-substitution
  "Reads as shell, inside a string too."
  {:open #"^\$\(" :close #"^\)" :lexicon (fn [] shell-in-substitution) :open-kind :reader :close-kind :reader})

(def ^:private shell-double-quoted
  {:spans []
   :regions [command-substitution]
   :patterns (into [[:string #"^\\."]]
                   (conj shell-variables
                         [:string #"^[^\"\\$]+"]
                         [:string #"^\$"]))
   :word-kind (fn [_word _previous _line _end] :string)
   :insignificant #{}})

(defn- heredoc-fits?
  "Not in the here-string cat <<< word, nor in the shift of ((1 << bits))."
  [_previous line position]
  (let [before (subs line 0 position)]
    (not (or (string/ends-with? before "<")
             (> (count (re-seq #"\(\(" before)) (count (re-seq #"\)\)" before)))))))

(def ^:private shell-lexicon
  {:spans [{:open "$'" :close "'" :escape "\\" :kind :string}
           {:open "'" :close "'" :kind :string}
           {:open "`" :close "`" :escape "\\" :kind :string}]
   :regions [{:open #"^\"" :close #"^\"" :lexicon shell-double-quoted :open-kind :string :close-kind :string}
             command-substitution
             {:open #"^<<-?\s*(['\"]?)([A-Za-z_][A-Za-z0-9_]*)\1"
              :fits? heredoc-fits?
              :close-for (fn [found] (re-pattern (str "^\\s*" (nth found 2) "\\s*$")))
              :next-line? true
              :lexicon heredoc-body
              :open-kind :reader
              :close-kind :reader}]
   :patterns (into [spacing [:comment #"^#.*"]]
                   (concat shell-variables
                           [[:text #"^\\.?"]
                            [:number #"^\d+(?![\w./#-])"]
                            [:keyword #"^--?[A-Za-z][\w-]*"]
                            brackets
                            [:word #"^[^\s;&|<>(){}\[\]\"'`$\\#][^\s;&|<>(){}\[\]\"'`$\\]*"]]))
   :word-kind shell-word-kind
   :insignificant #{:space :comment}})

(def ^:private shell-in-substitution
  "Tells its own brackets from the one that ends it, as in $((a + (b * 2)))."
  (update shell-lexicon :regions conj {:open #"^\(" :open-kind :bracket :close #"^\)" :close-kind :bracket :lexicon :self}))

(def look
  {:id :shell :label "Shell" :tag "sh"
   :extensions #{"sh" "bash" "zsh" "ksh"}
   :file-names #{".bashrc" ".bash_profile" ".zshrc" ".profile"}
   :shebangs #{"sh" "bash" "zsh" "ksh" "dash" "ash"}
   :line-comment "#"
   :words {:unit ["script" "scripts"] :uses "Uses" :used-by "Used by"}
   :cycles :warning
   :names names/naming
   :analyzed? true
   :lexicon shell-lexicon
   :accent {:day [0.72 0.12 190] :night [0.84 0.12 190]}
   :cycle-advice "Only a guard stops scripts that source each other."
   :theme-scopes {:keyword ["support.function.builtin" "support.function"]}
   :editor-ids #{"shellscript"}})
