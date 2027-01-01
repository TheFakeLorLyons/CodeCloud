(ns codecloud.vscode.settings
  "CodeCloud's settings, with their defaults and limits."
  (:require [codecloud.agents.tools :as tools]
            [codecloud.collections :as collections]
            [codecloud.model.config :as config]
            [codecloud.presentation.environments :as environments]
            [codecloud.vscode.api.configuration :as configuration]))

(def ^:private section "codecloud")

(defn zoom-out-threshold
  "In percent."
  []
  (collections/clamp 100 200 (configuration/setting section "zoomOutThreshold" 150)))

(defn standard-zoom-keys?
  "Whether the usual zoom keys zoom toward the cloud."
  []
  (true? (configuration/setting section "useStandardZoomKeys" true)))

(defn spaces []
  (environments/spaces-from-setting (configuration/data-setting section "spaces")))

(defn sky-mode
  "A built-in environment's keyword, or a described space's name."
  [described-spaces]
  (environments/chosen-id (configuration/setting section "sky" (name environments/default-id)) described-spaces))

(defn save-sky-mode! [chosen-mode]
  (configuration/update-setting! section "sky" (name chosen-mode)))

(defn simple-color
  "As #rrggbb, or nil for the editor theme's."
  []
  (environments/chosen-color (configuration/setting section "simpleColor" "")))

(defn save-simple-color!
  "nil takes the setting away."
  [color-hex]
  (configuration/update-setting! section "simpleColor" (or color-hex js/undefined)))

(defn toolbar-colors
  ":colored, :plain, or a map of icon names to #rrggbb."
  []
  (let [chosen (configuration/data-setting section "toolbarColors")]
    (cond
      (= "plain" chosen) :plain
      (map? chosen) (into {}
                          (keep (fn [[icon-name color-text]]
                                  (when-let [color-hex (environments/chosen-color color-text)]
                                    [icon-name color-hex])))
                          chosen)
      :else :colored)))

(defn page-commands []
  (let [entries (configuration/data-setting section "pageCommands")]
    (into []
          (comp (filter map?) (keep #(config/command-entry (update-keys % keyword))))
          (when (sequential? entries) entries))))

(defn save-toolbar-colors!
  "Takes the setting away unless :plain."
  [chosen-colors]
  (configuration/update-setting! section "toolbarColors" (if (= :plain chosen-colors) "plain" js/undefined)))

(defn editor-colors? []
  (true? (configuration/setting section "editorColors" false)))

(defn save-editor-colors! [on?]
  (configuration/update-setting! section "editorColors" (boolean on?)))

(defn definition-preview? []
  (not (false? (configuration/setting section "definitionPreview" true))))

(defn save-definition-preview! [on?]
  (configuration/update-setting! section "definitionPreview" (boolean on?)))

(defn- text-setting
  "`otherwise` for one left blank."
  [setting otherwise]
  (or (collections/trimmed (configuration/setting section setting otherwise)) otherwise))

(defn program-path
  "Set for a program that makes models, or nil."
  [setting]
  (text-setting setting nil))

(defn history-limit []
  (collections/clamp 0 400 (configuration/setting section "historyLimit" 60)))

(defn agents-enabled? []
  (true? (configuration/setting section "agents.enabled" true)))

(defn agents-address
  "127.0.0.1 keeps the hub to this computer."
  []
  (text-setting "agents.address" "127.0.0.1"))

(defn agents-reporting []
  (let [chosen (keyword (configuration/setting section "agents.reporting" "full"))]
    (if (some #{chosen} tools/reporting-levels) chosen :full)))

(defn save-agents-reporting! [level]
  (when (some #{level} tools/reporting-levels)
    (configuration/update-setting! section "agents.reporting" (name level))))

(defn listen-on-tours? []
  (true? (configuration/setting section "agents.listenOnTours" false)))

(defn save-listen-on-tours! [listen?]
  (configuration/update-setting! section "agents.listenOnTours" (true? listen?)))

(defn show-tests? []
  (true? (configuration/setting section "agents.showTests" true)))

(defn agents-wavescope-bands
  ":fine or :all."
  []
  (let [chosen (keyword (configuration/setting section "agents.wavescopeBands" "fine"))]
    (if (some #{chosen} tools/wavescope-bands) chosen :fine)))

(defn save-agents-wavescope-bands! [bands]
  (when (some #{bands} tools/wavescope-bands)
    (configuration/update-setting! section "agents.wavescopeBands" (name bands))))

(defn assistant-cache-lifetime []
  (if (= "1h" (configuration/setting section "assistant.cacheLifetime" "5m")) "1h" "5m"))

(defn agents-claude-command []
  (text-setting "agents.claudeCommand" "claude"))

(defn shell-full-screen-commands
  "Programs that draw over the whole screen, which need a real terminal."
  []
  (let [listed (configuration/setting section "shell.fullScreenCommands" nil)]
    (if (array? listed)
      (filterv string? (array-seq listed))
      [])))

(defn agents-port
  "0 for the workspace's own."
  []
  (let [port (configuration/setting section "agents.port" 0)]
    (if (and (integer? port) (<= 0 port 65535)) port 0)))
