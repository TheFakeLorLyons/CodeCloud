(ns codecloud.vscode.settings
  "CodeCloud's settings in VS Code, read with their defaults and limits."
  (:require [clojure.string :as string]
            [codecloud.agents.tools :as tools]
            [codecloud.collections :as collections]
            [codecloud.presentation.environments :as environments]
            [codecloud.presentation.page-commands :as page-commands]
            [codecloud.vscode.api.configuration :as configuration]))

(def ^:private section "codecloud")

(defn zoom-out-threshold
  "How far, in percent, the editor zooms out before the cloud opens."
  []
  (collections/clamp 100 200 (configuration/setting section "zoomOutThreshold" 150)))

(defn standard-zoom-keys?
  "True when the usual zoom keys zoom source files toward the cloud."
  []
  (true? (configuration/setting section "useStandardZoomKeys" true)))

(defn spaces
  "The spaces the person describes for the cloud to float in."
  []
  (environments/spaces-from-setting (configuration/data-setting section "spaces")))

(defn sky-mode
  "The environment chosen for the cloud, a built-in environment's keyword
  or a described space's name."
  [described-spaces]
  (environments/chosen-id (configuration/setting section "sky" (name environments/default-id)) described-spaces))

(defn save-sky-mode! [chosen-mode]
  (configuration/update-setting! section "sky" (name chosen-mode)))

(defn simple-color
  "The color chosen for Simple as #rrggbb, or nil for the editor theme's."
  []
  (environments/chosen-color (configuration/setting section "simpleColor" "")))

(defn save-simple-color!
  "Keeps `color-hex` as Simple's color, or with nil takes the setting
  away, so Simple follows the editor theme again."
  [color-hex]
  (configuration/update-setting! section "simpleColor" (or color-hex js/undefined)))

(defn toolbar-colors
  "How the toolbar's icons are colored, :colored with a color each, :plain
  in the text color, or a map of icon names to colors as #rrggbb over the
  colored ones."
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

(defn page-commands
  "The commands the codecloud.pageCommands setting adds to every page's
  right-click menu."
  []
  (let [entries (configuration/data-setting section "pageCommands")]
    (into [] (keep page-commands/from-setting) (when (sequential? entries) entries))))

(defn save-toolbar-colors!
  "Draws the toolbar's icons plain, for :plain, or in their colors,
  taking the setting away so it falls back to them."
  [chosen-colors]
  (configuration/update-setting! section "toolbarColors" (if (= :plain chosen-colors) "plain" js/undefined)))

(defn editor-colors?
  "True when code on pages takes the editor theme's colors."
  []
  (true? (configuration/setting section "editorColors" false)))

(defn save-editor-colors! [on?]
  (configuration/update-setting! section "editorColors" (boolean on?)))

(defn definition-preview?
  "True unless the viewer turned off the preview of a definition while
  Ctrl or Cmd is held over its name."
  []
  (not (false? (configuration/setting section "definitionPreview" true))))

(defn save-definition-preview! [on?]
  (configuration/update-setting! section "definitionPreview" (boolean on?)))

(defn history-limit
  "Most commits the timeline offers."
  []
  (collections/clamp 0 400 (configuration/setting section "historyLimit" 60)))

(defn agents-enabled? []
  (true? (configuration/setting section "agents.enabled" true)))

(defn agents-address
  "The address the agent hub listens on; 127.0.0.1 keeps it to this
  computer."
  []
  (let [address (configuration/setting section "agents.address" "127.0.0.1")]
    (if (and (string? address) (not (string/blank? address)))
      (string/trim address)
      "127.0.0.1")))

(defn agents-reporting []
  (let [chosen (keyword (configuration/setting section "agents.reporting" "full"))]
    (if (some #{chosen} tools/reporting-levels) chosen :full)))

(defn save-agents-reporting! [level]
  (when (some #{level} tools/reporting-levels)
    (configuration/update-setting! section "agents.reporting" (name level))))

(defn agents-wavescope-bands
  "How much of wavescope's view around a line agents get, :fine unless
  codecloud.agents.wavescopeBands asks for :all."
  []
  (let [chosen (keyword (configuration/setting section "agents.wavescopeBands" "fine"))]
    (if (some #{chosen} tools/wavescope-bands) chosen :fine)))

(defn save-agents-wavescope-bands! [bands]
  (when (some #{bands} tools/wavescope-bands)
    (configuration/update-setting! section "agents.wavescopeBands" (name bands))))

(defn assistant-cache-lifetime []
  (if (= "1h" (configuration/setting section "assistant.cacheLifetime" "5m")) "1h" "5m"))

(defn agents-claude-command
  "The command that runs Claude Code, claude unless the setting names
  another."
  []
  (let [command (configuration/setting section "agents.claudeCommand" "claude")]
    (if (and (string? command) (not (string/blank? command))) (string/trim command) "claude")))

(defn shell-full-screen-commands
  "Programs that draw over the whole screen, which a shell tab reading
  lines runs in VS Code's terminal, as the setting lists them."
  []
  (let [listed (configuration/setting section "shell.fullScreenCommands" nil)]
    (if (array? listed)
      (vec (filter string? (array-seq listed)))
      [])))

(defn agents-port
  "The port the setting asks the agent hub to take, or 0 for the
  workspace's own."
  []
  (let [port (configuration/setting section "agents.port" 0)]
    (if (and (integer? port) (<= 0 port 65535)) port 0)))
