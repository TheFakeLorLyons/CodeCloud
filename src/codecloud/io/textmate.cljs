(ns codecloud.io.textmate
  "Runs TextMate grammars as VS Code does."
  (:require ["fs" :as fs]
            ["vscode-oniguruma" :as oniguruma]
            ["vscode-textmate" :as textmate]
            [clojure.string :as string]
            [codecloud.io.files :as files]
            [codecloud.io.task :as task]))

(defonce ^:private regex-library (atom nil))

(defn- regex-library! [wasm-path]
  (or @regex-library
      (reset! regex-library
              (-> (.readFile (.-promises fs) wasm-path)
                  (task/then #(oniguruma/loadWASM %))
                  (task/then (fn [_]
                               #js {:createOnigScanner (fn [patterns] (oniguruma/createOnigScanner patterns))
                                    :createOnigString (fn [text] (oniguruma/createOnigString text))}))))))

(defn registry
  "`grammar-of` gives a scope's {:path}, `injections-of` the scopes
  injecting into it."
  [wasm-path grammar-of injections-of]
  (textmate/Registry.
   #js {:onigLib (regex-library! wasm-path)
        :loadGrammar (fn [scope-name]
                       (if-let [{grammar-path :path} (grammar-of scope-name)]
                         (task/then (files/read-text grammar-path)
                                    #(when % (textmate/parseRawGrammar % grammar-path)))
                         (task/resolved nil)))
        :getInjections (fn [scope-name] (clj->js (injections-of scope-name)))}))

(defn- line-marks [line-number ^js tokens kind-of]
  (reduce (fn [marks ^js token]
            (let [kind (kind-of (.-scopes token))
                  column (.-startIndex token)
                  length (- (.-endIndex token) column)
                  [_ last-column last-length last-kind] (peek marks)]
              (cond
                (or (nil? kind) (= :text kind) (zero? length)) marks
                (and (= kind last-kind) (= column (+ last-column last-length)))
                (conj (pop marks) [line-number last-column (+ last-length length) kind])
                :else (conj marks [line-number column length kind]))))
          []
          tokens))

(defn tokens
  "Promise of [line column length kind] tokens. Lines longer than VS Code
  colors stay plain."
  [^js grammar-registry scope-name text kind-of]
  (task/then (.loadGrammar grammar-registry scope-name)
             (fn [^js grammar]
               (when grammar
                 (let [longest-colored-line 20000]
                   (loop [remaining (string/split-lines text)
                          line-number 0
                          state textmate/INITIAL
                          marks []]
                     (if-let [[line-text & more] (seq remaining)]
                       (if (> (count line-text) longest-colored-line)
                         (recur more (inc line-number) state marks)
                         (let [^js result (.tokenizeLine grammar line-text state)]
                           (recur more (inc line-number) (.-ruleStack result)
                                  (into marks (line-marks line-number (.-tokens result) kind-of)))))
                       marks)))))))
