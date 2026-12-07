(ns codecloud.vscode.language-answers
  "VS Code's language feature results as the answers the protocol's intents
  name. Lines and columns count from zero, except symbol lines, which count
  from one as definitions' do."
  (:require [clojure.string :as string]
            [codecloud.io.files :as files]))

(defn symbols
  "Document symbols, nested or flat, as definitions {:name :kind :line
  :end-line}, `kind-name` naming a symbol kind number, such as Class."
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
  "Semantic tokens from their packed numbers, five to a token, each line
  and start relative to the token before, as [line column length type
  modifiers] by `legend`'s names."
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
  "The Markdown of hovers' contents, plain or marked strings, separated by
  rules, or nil when they say nothing."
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
  "A location or location link as {:path :line :column}, the path as the
  view names files."
  [root-directory ^js found]
  (let [^js target (or (.-targetUri found) (.-uri found))
        ^js span (or (.-targetSelectionRange found) (.-targetRange found) (.-range found))]
    {:path (files/relative-path root-directory (.-fsPath target))
     :line (.. span -start -line)
     :column (.. span -start -character)}))
