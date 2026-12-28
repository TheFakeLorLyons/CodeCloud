(ns codecloud.vscode.language-answers
  "VS Code's results as the answers the protocol names. Zero-based, except
  the lines of symbols."
  (:require [clojure.string :as string]
            [codecloud.io.files :as files]))

(defn symbols
  "[{:name :kind :line :end-line}]. `kind-name` names a symbol kind's number."
  [found-symbols kind-name]
  (vec (mapcat (fn [^js found]
                 (let [^js span (or (.-range found) (.. found -location -range))]
                   (cons {:name (.-name found)
                          :kind (keyword (string/lower-case (kind-name (.-kind found))))
                          :line (inc (.. span -start -line))
                          :end-line (inc (.. span -end -line))}
                         (symbols (or (.-children found) []) kind-name))))
               found-symbols)))

(defn tokens
  "[[line column length type modifiers]]. `packed` has five numbers for
  each token, relative to the one before."
  [^js legend ^js packed]
  (let [types (vec (.-tokenTypes legend))
        modifier-names (vec (.-tokenModifiers legend))
        data (.-data packed)
        numbers-per-token 5]
    (loop [index 0 line 0 column 0 decoded (transient [])]
      (if (< index (.-length data))
        (let [line-step (aget data index)
              line (+ line line-step)
              column (if (zero? line-step) (+ column (aget data (+ index 1))) (aget data (+ index 1)))
              modifier-bits (aget data (+ index 4))
              modifiers (vec (keep-indexed (fn [bit modifier] (when (bit-test modifier-bits bit) (keyword modifier)))
                                           modifier-names))]
          (recur (+ index numbers-per-token) line column
                 (conj! decoded [line column (aget data (+ index 2)) (keyword (get types (aget data (+ index 3)))) modifiers])))
        (persistent! decoded)))))

(defn hover-markdown
  "nil when the hovers say nothing."
  [hovers]
  (let [texts (for [^js hover hovers
                    ^js content (.-contents hover)
                    :let [text (cond
                                 (string? content) content
                                 (.-language content) (str "```" (.-language content) "\n" (.-value content) "\n```")
                                 :else (.-value content))]
                    :when (not (string/blank? text))]
                text)]
    (when (seq texts) (string/join "\n\n---\n\n" texts))))

(defn location
  "{:path :line :column}. A place in no file on disk, as inside a jar, also
  has its :uri, the only way to open it."
  [root-directory ^js found]
  (let [^js target (or (.-targetUri found) (.-uri found))
        ^js span (or (.-targetSelectionRange found) (.-targetRange found) (.-range found))
        place {:line (.. span -start -line) :column (.. span -start -character)}]
    (if (= "file" (.-scheme target))
      (assoc place :path (files/relative-path root-directory (.-fsPath target)))
      (assoc place :path (.-path target) :uri (.toString target)))))
