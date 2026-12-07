(ns codecloud.vscode.api.theme
  "The color theme, and the fonts and editor settings code shows in."
  (:require [clojure.string :as string]
            [codecloud.vscode.api :as api]))

(defn theme-kind-name
  "The kind of the editor theme, one of :light, :dark, :high-contrast, and
  :high-contrast-light."
  []
  (let [kind (.. api/vscode -window -activeColorTheme -kind)
        ^js kinds (.-ColorThemeKind api/vscode)]
    (condp = kind
      (.-Light kinds) :light
      (.-HighContrast kinds) :high-contrast
      (.-HighContrastLight kinds) :high-contrast-light
      :dark)))

(defn theme-kind
  "The editor theme as :light or :dark; high contrast themes count by
  their background."
  []
  (if (contains? #{:light :high-contrast-light} (theme-kind-name)) :light :dark))

(defn on-theme-change! [handler]
  (.onDidChangeActiveColorTheme (.-window api/vscode) (fn [_] (handler (theme-kind)))))

(defn editor-setting
  "Value of the editor setting `setting-key` as code in `language-id`
  sees it, that language's own settings included, or `fallback`."
  [language-id setting-key fallback]
  (let [value (.get (.getConfiguration (.-workspace api/vscode) "editor" #js {:languageId language-id}) setting-key)]
    (if (nil? value) fallback value)))

(defn terminal-font
  "The font VS Code's terminal draws in, as {:family :size}: the
  terminal's own family and size, or else the editor's."
  []
  (let [^js terminal-settings (.getConfiguration (.-workspace api/vscode) "terminal.integrated")
        ^js editor-settings (.getConfiguration (.-workspace api/vscode) "editor")
        family (.get terminal-settings "fontFamily")
        size (.get terminal-settings "fontSize")]
    {:family (if (string/blank? family) (.get editor-settings "fontFamily") family)
     :size (if (and (number? size) (pos? size)) size (.get editor-settings "fontSize"))}))

(defn editor-font
  "The editor's font family, size, and line height as code in
  `language-id` shows them, including that language's own settings."
  [language-id]
  {:family (editor-setting language-id "fontFamily" nil)
   :size (editor-setting language-id "fontSize" nil)
   :line-height (editor-setting language-id "lineHeight" nil)})
