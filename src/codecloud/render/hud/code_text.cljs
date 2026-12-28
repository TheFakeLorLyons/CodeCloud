(ns codecloud.render.hud.code-text
  "Code in panes, colored as on a page. Its spans hold both skies' colors,
  and the stylesheet picks one."
  (:require [codecloud.languages.catalog :as catalog]
            [codecloud.presentation.code-colors :as code-colors]
            [codecloud.presentation.highlight :as highlight]
            [codecloud.render.dom :as dom]))

(defn- token-span
  "[hiccup next-depth]."
  [code-colors family depth [kind text :as token]]
  (let [[token-depth next-depth] (highlight/bracket-step depth token)
        {:keys [italic? bold?]} (code-colors/style code-colors :day kind family)
        shown-color (fn [sky]
                      (or (when (= :bracket kind) (code-colors/bracket-color code-colors sky token-depth))
                          (:color (code-colors/style code-colors sky kind family))))]
    [(if (= :space kind)
       text
       [:span.code-token {:style (cond-> {:--day (shown-color :day) :--night (shown-color :night)}
                                   italic? (assoc :font-style "italic")
                                   bold? (assoc :font-weight "700"))}
        text])
     next-depth]))

(defn line-spans
  "`depth` counts the brackets open before the line."
  [code-colors family tokens depth]
  (first (reduce (fn [[spans depth-now] token]
                   (let [[span next-depth] (token-span code-colors family depth-now token)]
                     [(conj spans span) next-depth]))
                 [[] depth]
                 tokens)))

(defn color-samples!
  "Colors the Markdown code blocks inside `root` that name a language."
  [^js root code-colors]
  (doseq [^js block (array-seq (.querySelectorAll root ".md-code[data-language]"))
          :let [language-id (catalog/language-named (.. block -dataset -language))]
          :when language-id]
    (let [^js code (.-firstElementChild block)
          token-lines (highlight/tokenize-lines language-id (.split (.-textContent code) "\n"))
          family (catalog/language-family language-id)]
      (dom/replace-children! code
                             (apply concat
                                    (interpose ["\n"]
                                               (map #(line-spans code-colors family %1 %2)
                                                    token-lines
                                                    (highlight/line-bracket-depths token-lines))))))))
