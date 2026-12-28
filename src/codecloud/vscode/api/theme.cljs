(ns codecloud.vscode.api.theme
  "The color theme, and the editor's and terminal's fonts."
  (:require [clojure.string :as string]
            [codecloud.vscode.api :as api]))

(defn theme-kind-name
  ":light, :dark, :high-contrast, or :high-contrast-light."
  []
  (let [kind (.. api/vscode -window -activeColorTheme -kind)
        ^js kinds (.-ColorThemeKind api/vscode)]
    (condp = kind
      (.-Light kinds) :light
      (.-HighContrast kinds) :high-contrast
      (.-HighContrastLight kinds) :high-contrast-light
      :dark)))

(defn theme-kind
  ":light or :dark."
  []
  (if (contains? #{:light :high-contrast-light} (theme-kind-name)) :light :dark))

(defn on-theme-change! [handler]
  (.onDidChangeActiveColorTheme (.-window api/vscode) (fn [_] (handler (theme-kind)))))

(defn editor-setting
  "As code in `language-id` has it."
  [language-id setting-key fallback]
  (let [value (.get (.getConfiguration (.-workspace api/vscode) "editor" #js {:languageId language-id}) setting-key)]
    (if (nil? value) fallback value)))

(defn terminal-font
  "{:family :size}, the editor's where the terminal has none."
  []
  (let [^js terminal-settings (.getConfiguration (.-workspace api/vscode) "terminal.integrated")
        ^js editor-settings (.getConfiguration (.-workspace api/vscode) "editor")
        family (.get terminal-settings "fontFamily")
        size (.get terminal-settings "fontSize")]
    {:family (if (string/blank? family) (.get editor-settings "fontFamily") family)
     :size (if (and (number? size) (pos? size)) size (.get editor-settings "fontSize"))}))

(defn editor-font [language-id]
  {:family (editor-setting language-id "fontFamily" nil)
   :size (editor-setting language-id "fontSize" nil)
   :line-height (editor-setting language-id "lineHeight" nil)})
