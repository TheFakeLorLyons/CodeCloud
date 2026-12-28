(ns codecloud.vscode.editor-theme
  "The code colors of the editor's theme, read from its extension's files,
  with the person's customizations."
  (:require [codecloud.io.task :as task]
            [codecloud.io.theme-files :as theme-files]
            [codecloud.presentation.code-colors :as code-colors]
            [codecloud.vscode.api.configuration :as configuration]
            [codecloud.vscode.api.extensions :as vscode-extensions]
            [codecloud.vscode.api.theme :as theme]))

(def ^:private ui-theme-kinds {"vs" :light "vs-dark" :dark "hc-black" :high-contrast "hc-light" :high-contrast-light})

(def ^:private preferred-theme-settings
  "For when the editor follows the system's look."
  {:light "preferredLightColorTheme"
   :dark "preferredDarkColorTheme"
   :high-contrast "preferredHighContrastColorTheme"
   :high-contrast-light "preferredHighContrastLightColorTheme"})

(defn- active-theme
  "Its contribution, or nil when no extension has it."
  []
  (let [themes (vscode-extensions/theme-contributions)
        named (fn [theme-id]
                (when (string? theme-id)
                  (or (some #(when (= theme-id (:id %)) %) themes)
                      (some #(when (= theme-id (:label %)) %) themes))))
        shown-kind (theme/theme-kind-name)
        chosen (named (configuration/setting "workbench" "colorTheme" nil))]
    (if (and chosen (= shown-kind (get ui-theme-kinds (:ui-theme chosen))))
      chosen
      (or (named (configuration/setting "workbench" (get preferred-theme-settings shown-kind) nil))
          chosen))))

(defn read-code-colors
  "Resolves to nil when the theme can't be read. Bracket colors are those
  of `language-id`."
  [language-id]
  (-> (task/resolved nil)
      (task/then (fn [_]
                   (when-let [{:keys [id label ui-theme] theme-path :path} (active-theme)]
                     (task/then (theme-files/read-theme theme-path)
                                (fn [{:keys [colors token-colors]}]
                                  (when (seq token-colors)
                                    (code-colors/theme-colors
                                     {:theme-id (or id label)
                                      :dark? (contains? #{:dark :high-contrast}
                                                        (get ui-theme-kinds ui-theme (theme/theme-kind-name)))
                                      :colors colors
                                      :token-colors token-colors
                                      :token-customizations (configuration/data-setting "editor" "tokenColorCustomizations")
                                      :color-customizations (configuration/data-setting "workbench" "colorCustomizations")
                                      :bracket-pairs? (true? (theme/editor-setting language-id
                                                                                   "bracketPairColorization.enabled"
                                                                                   true))})))))))
      (task/recover (fn [_error] nil))))
