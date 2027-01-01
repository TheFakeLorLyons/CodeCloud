(ns codecloud.e2e.vscode
  "A real VS Code, driven over the DevTools protocol. Each launch has its
  own folders, port, and on Linux display."
  (:require ["fs" :as fs]
            ["os" :as os]
            ["path" :as path]
            ["playwright$default" :as playwright]
            [clojure.string :as string]
            [codecloud.e2e.agent :as agent]
            [codecloud.e2e.browser :as browser]
            [codecloud.e2e.check :as check]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.job :as job]
            [codecloud.e2e.process :as process]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(def ^:private linux? (= "linux" js/process.platform))

(def base-settings
  {"workbench.startupEditor" "none"
   "security.workspace.trust.enabled" false
   "update.mode" "none"
   "telemetry.telemetryLevel" "off"
   "extensions.autoUpdate" false
   "extensions.autoCheckUpdates" false
   "window.restoreWindows" "none"
   "workbench.tips.enabled" false
   "workbench.enableExperiments" false
   "git.openRepositoryInParentFolders" "never"
   "files.hotExit" "off"})

;; Launching

(defn- own-display?
  "An Xvfb display for each, so windows never take each other's focus."
  []
  (and linux? (not (and (job/headed?) (not (string/blank? (job/setting "DISPLAY")))))))

(defn- start-display! []
  (p/create
   (fn [fulfill reject]
     (let [child (process/start! "Xvfb" ["-displayfd" "1" "-screen" "0" "1600x1000x24" "-nolisten" "tcp"] {:pipe-output? true})]
       (check/on-finish! #(process/kill-tree! child))
       (.once child "error" (fn [_error]
                              (reject (js/Error. "Xvfb did not start; install the xvfb package, or run with --headed"))))
       (if-let [output (.-stdout child)]
         (.once output "data" (fn [data] (fulfill (str ":" (string/trim (str data))))))
         (reject (js/Error. "Xvfb gave no output")))))))

(defn- front!
  "On a shared desktop, only the window in front has the keyboard."
  [page]
  (when-not (own-display?)
    (let [settle-milliseconds 300]
      (p/do (.catch (.bringToFront page) (constantly nil))
            (wait/pause settle-milliseconds)))))

(defn- launch-arguments
  "VS Code takes the word after an unknown switch as its value, so
  Chromium's switches come first and the folder last."
  [{:keys [port user-directory extensions-directory logs-directory extension-paths folder scale]}]
  (concat [(str "--remote-debugging-port=" port)]
          ;; Without a keyring, secret storage needs Chromium's basic store.
          (when linux? ["--no-sandbox" "--password-store=basic"])
          (when-not (job/gpu?) ["--use-angle=swiftshader" "--enable-unsafe-swiftshader" "--ignore-gpu-blocklist"])
          ["--disable-component-update"]
          (when scale [(str "--force-device-scale-factor=" scale)])
          [(str "--user-data-dir=" user-directory)
           (str "--extensions-dir=" extensions-directory)
           (str "--logsPath=" logs-directory)
           "--disable-workspace-trust" "--skip-welcome" "--skip-release-notes" "--new-window"]
          (map #(str "--extensionDevelopmentPath=" %) extension-paths)
          [folder]))

(defn- workbench-page [cdp-browser]
  (wait/until (fn []
                (p/let [pages (vec (mapcat #(.pages %) (.contexts cdp-browser)))
                        marked (p/all (map (fn [page] (p/catch (dom/present? page ".monaco-workbench") (constantly false)))
                                           pages))]
                  (some (fn [[page workbench?]] (when workbench? page)) (map vector pages marked))))
              60000
              500))

(defn launch!
  "Resolves to {:page :directory :logs :settings-file}."
  ([folder] (launch! folder {}))
  ([folder settings] (launch! folder settings {}))
  ([folder settings {:keys [env extension-paths scale]}]
   (p/let [directory (path/join (job/work-directory) (str "vscode-" (js/Date.now)))
           ;; VS Code's socket lives in the user folder, and a socket path
           ;; must stay under about a hundred characters.
           user-directory (fs/mkdtempSync (path/join (if process/windows? (os/tmpdir) "/tmp") "cce-"))
           _ (check/on-finish! #(process/delete! user-directory))
           settings-file (path/join user-directory "User" "settings.json")
           extensions-directory (path/join directory "extensions")
           logs-directory (path/join directory "logs")
           _ (fs/mkdirSync (path/dirname settings-file) #js {:recursive true})
           _ (fs/writeFileSync settings-file (js/JSON.stringify (clj->js (merge base-settings settings)) nil 2))
           _ (fs/cpSync (job/setting "CODECLOUD_E2E_EXTENSIONS") extensions-directory #js {:recursive true})
           port (process/free-port)
           display-name (if (own-display?) (start-display!) (job/setting "DISPLAY"))
           child (process/start! (job/setting "CODECLOUD_E2E_VSCODE")
                                 (launch-arguments {:port port :user-directory user-directory
                                                    :extensions-directory extensions-directory
                                                    :logs-directory logs-directory :extension-paths extension-paths
                                                    :folder folder :scale scale})
                                 {:env (cond-> (or env {}) display-name (assoc "DISPLAY" display-name))
                                  :log-file (path/join directory "vscode.log")})
           _ (check/on-finish! #(process/kill-tree! child))
           cdp-browser (wait/until #(.catch (.connectOverCDP (.-chromium playwright) (str "http://127.0.0.1:" port)
                                                             #js {:timeout 10000})
                                            (constantly nil))
                                   60000 500)
           _ (when-not cdp-browser (throw (js/Error. "VS Code never opened its debugging port")))
           _ (check/on-finish! #(.catch (.close cdp-browser) (constantly nil)))
           page (workbench-page cdp-browser)]
     (when-not page (throw (js/Error. "VS Code never showed its workbench")))
     (front! page)
     (browser/screenshot-on-failure! page "vscode")
     {:page page :directory directory :logs logs-directory :settings-file settings-file})))

(defn write-settings!
  "Over the defaults. VS Code takes them up while it runs."
  [{:keys [settings-file]} settings]
  (fs/writeFileSync settings-file (js/JSON.stringify (clj->js (merge base-settings settings)) nil 2)))

;; The quick input

(defn quick-pick-rows [page]
  (dom/texts page ".quick-input-widget .monaco-list-row"))

(defn- quick-input-field [page]
  (.locator page ".quick-input-widget .quick-input-box input"))

(defn- open-quick-input!
  "Resolves to whether the field took `text`, which goes in directly, since
  typed keys would reach the cloud's webview whenever it has the focus. A
  click on the status bar takes the focus back between tries."
  [page key-name text]
  (p/loop [attempts 3]
    (p/let [_ (front! page)
            _ (.press (.-keyboard page) key-name)
            shown (wait/until #(dom/visible? page ".quick-input-widget input") 3000)]
      (cond
        shown (let [field (quick-input-field page)
                    patience-milliseconds 3000]
                (p/catch (p/let [prefix (dom/evaluate field "field => field.value.slice(0, field.selectionStart)")
                                 _ (.fill field (str prefix text) #js {:timeout patience-milliseconds})]
                           true)
                         (constantly false)))
        (pos? attempts) (p/do (dom/evaluate page "() => document.activeElement && document.activeElement.blur()")
                              (.catch (.click (.locator page ".part.statusbar") #js {:position #js {:x 700 :y 10}})
                                      (constantly nil))
                              (p/recur (dec attempts)))
        :else (throw (js/Error. (str "VS Code's quick input never opened for " key-name)))))))

(defn- pick-row!
  "Resolves to whether the row was there. Rests the pointer on the status
  bar, so no hover covers the toolbar."
  [page index]
  (let [patience-milliseconds 5000]
    (p/catch (p/let [_ (.click (.nth (.locator page ".quick-input-widget .monaco-list-row") index)
                               #js {:timeout patience-milliseconds})
                     {:keys [x y width height]} (dom/box page ".part.statusbar")]
               (when x (.move (.-mouse page) (+ x (/ width 2)) (+ y (/ height 2))))
               true)
             (constantly false))))

(defn quick-input-asking!
  "So keys typed next miss a palette that is still closing."
  [page wanted]
  (wait/until #(p/let [shown (dom/visible? page ".quick-input-widget input")
                       found (dom/texts page (str ".quick-input-widget .quick-input-titlebar, "
                                                  ".quick-input-widget .quick-input-message, "
                                                  ".quick-input-widget .quick-input-header .monaco-button"))]
                 (and shown (some (fn [text] (string/includes? text wanted)) found)))
              15000))

(defn quick-input-keeps-keyboard?
  "Whether what is typed goes to the box titled `title`, once VS Code has had
  time to give the keyboard elsewhere."
  [page title]
  (let [settle-milliseconds 700]
    (p/do (quick-input-asking! page title)
          (wait/pause settle-milliseconds)
          (dom/evaluate page "() => Boolean(document.activeElement && document.activeElement.matches('.quick-input-widget .quick-input-box input'))"))))

(defn answer-input!
  "Resolves to whether the box showed and took the answer. Replaces the value
  it offers. Presses Enter again when the first went elsewhere."
  [page wanted text]
  (p/let [asking (quick-input-asking! page wanted)]
    (when asking
      (p/let [field (quick-input-field page)
              title-now #(dom/text page ".quick-input-widget .quick-input-titlebar")
              title (title-now)
              _ (.fill field text)
              patience-milliseconds 4000]
        (p/loop [attempts 2]
          (p/let [_ (.press field "Enter")
                  taken (wait/until #(p/let [shown (dom/visible? page ".quick-input-widget input")
                                             next-title (title-now)]
                                       (or (not shown) (not= title next-title)))
                                    patience-milliseconds)]
            (cond
              taken true
              (pos? attempts) (p/recur (dec attempts))
              :else false)))))))

(defn pick-choice!
  "Resolves to whether one showed. Searches the whole row, since the filter
  ignores descriptions."
  [page choice]
  (p/let [rows (wait/until #(p/let [rows (quick-pick-rows page)] (when (some (fn [row] (string/includes? row choice)) rows) rows)) 10000)
          index (first (keep-indexed (fn [index row] (when (string/includes? row choice) index)) rows))]
    (when index (pick-row! page index))))

(defn- run-palette-entry!
  "The exact title, since a longer one may come first."
  [page title]
  (p/loop [attempts 3]
    (p/let [_ (open-quick-input! page "F1" title)
            index (wait/until #(p/let [labels (dom/texts page ".quick-input-widget .monaco-list-row .label-name")]
                                 (first (keep-indexed (fn [index label] (when (= title (string/trim label)) index)) labels)))
                              10000)
            picked (when index (pick-row! page index))]
      (cond
        picked true
        (pos? attempts) (p/do (.press (.-keyboard page) "Escape")
                              (wait/pause 1000)
                              (p/recur (dec attempts)))
        :else (throw (js/Error. (str "the command palette never listed " title)))))))

(defn run-command!
  "Runs it again while `choice` isn't there yet, as while the hub starts."
  ([page title] (run-command! page title nil))
  ([page title choice]
   (if-not choice
     (run-palette-entry! page title)
     (p/loop [attempts 3]
       (p/let [_ (run-palette-entry! page title)
               picked (pick-choice! page choice)]
         (cond
           picked true
           (pos? attempts) (p/do (.press (.-keyboard page) "Escape")
                                 (wait/pause 2000)
                                 (p/recur (dec attempts)))
           :else (throw (js/Error. (str title " never offered " choice)))))))))

;; Editors

(defn- file-row
  "nil until the search lists it. A file opened earlier can lead the list."
  [page relative-path]
  (p/let [file-name (path/basename relative-path)
          folder (path/dirname relative-path)
          rows (dom/evaluate page "() => [...document.querySelectorAll('.quick-input-widget .monaco-list-row')]
              .map(row => [(row.querySelector('.label-name') || {}).textContent || '', row.textContent])")]
    (first (keep-indexed (fn [index [label text]]
                           (when (and (= file-name (string/trim label))
                                      (or (= "." folder) (string/includes? (string/replace text "\\" "/") folder)))
                             index))
                         rows))))

(defn open-file!
  "Resolves to whether its tab came to the front."
  [page relative-path]
  (let [file-name (path/basename relative-path)]
    (p/loop [attempts 3]
      (p/let [_ (open-quick-input! page "Control+P" relative-path)
              index (wait/until #(file-row page relative-path) 10000)
              _ (if index (pick-row! page index) (.press (.-keyboard page) "Escape"))
              opened (when index (wait/until #(dom/present? page (str ".tab.active[aria-label*='" file-name "']")) 10000))]
        (cond
          opened true
          (pos? attempts) (p/recur (dec attempts))
          :else false)))))

(defn go-to-line! [page line]
  (p/do (open-quick-input! page "Control+g" (str line))
        (wait/pause 300)
        (.press (quick-input-field page) "Enter")))

(defn line-end-texts
  "Where evaluation results show."
  [page]
  (dom/evaluate page "() => [...document.querySelectorAll('.monaco-editor .view-lines span')]
      .map(span => getComputedStyle(span, '::after').content)
      .filter(content => content && content !== 'none' && content !== 'normal')
      .map(content => content.replace(/^\"|\"$/g, ''))"))

(defn notifications [page]
  (dom/texts page ".notification-list-item-message"))

;; The cloud

(defn frame-at
  "Waits for it."
  [page url-part]
  (wait/until #(some (fn [frame] (when (string/includes? (.url frame) url-part) frame)) (.frames page)) 30000))

(defn cloud-frame
  "Waits for its toolbar, or nil."
  ([page] (cloud-frame page 60000))
  ([page patience]
   (wait/until (fn []
                 (p/let [frames (vec (remove #(.isDetached %) (.frames page)))
                         marked (p/all (map (fn [frame] (p/catch (dom/present? frame ".sky-button") (constantly false)))
                                            frames))]
                   (some (fn [[frame cloud?]] (when cloud? frame)) (map vector frames marked))))
               patience
               500)))

(defn enter-cloud! [page]
  (p/loop [attempts 2]
    (p/let [_ (run-command! page "CodeCloud: Enter Cloud View")
            frame (cloud-frame page 30000)
            shown (when frame (wait/until #(dom/visible? frame ".hud-title") 30000))]
      (cond
        shown frame
        (pos? attempts) (p/recur (dec attempts))
        :else (throw (js/Error. "the cloud never opened"))))))

(defn focus-cloud!
  "Clicks bare sky, and waits until the cloud has taken the click, which it
  holds back in case a second one follows."
  [frame]
  (p/let [settle-milliseconds 500
          box (dom/box frame "canvas")]
    (.click (.first (.locator frame "canvas")) #js {:position #js {:x 40 :y (- (:height box) 160)}})
    (wait/pause settle-milliseconds)))

(defn edit-in-cloud!
  "Resolves to the cloud's frame or nil. Needs codecloud.zoomOutThreshold at 100."
  [page relative-path]
  (p/let [_ (open-file! page relative-path)
          _ (run-command! page "CodeCloud: Zoom Out Toward the Cloud")
          frame (cloud-frame page 30000)
          ;; A click lands on the code once the flight to the page ends.
          _ (wait/pause 3500)
          box (when frame (dom/box frame "canvas"))
          editing (when box
                    (wait/until (fn []
                                  (p/let [_ (.click (.first (.locator frame "canvas"))
                                                    #js {:position #js {:x (/ (:width box) 2) :y (/ (:height box) 2)}})
                                          _ (wait/pause 1500)]
                                    (dom/focused? frame "edit-input")))
                                12000 0))]
    (when editing frame)))

(defn extension-log [{:keys [logs]}]
  (let [found (atom nil)]
    (letfn [(walk [directory]
              (doseq [entry (when (fs/existsSync directory) (fs/readdirSync directory #js {:withFileTypes true}))]
                (let [full (path/join directory (.-name entry))]
                  (cond
                    (.isDirectory entry) (walk full)
                    ;; Beside it lies VS Code's log of CodeCloud as an MCP server.
                    (and (string/ends-with? (.-name entry) "-CodeCloud.log")
                         (string/includes? directory "output_logging")) (reset! found full)))))]
      (walk logs))
    (if-let [log-file @found] (str (fs/readFileSync log-file "utf8")) "")))

;; Agents

(defn hub-url [editor]
  (wait/until #(second (re-find #"(?m)The agent hub serves MCP at (\S+?)\.?\s*$" (extension-log editor))) 30000 500))

(defn stand-in-options
  "Settings and environment that point Connect an Agent at the stand-in for
  Claude Code."
  [config-file]
  [{"codecloud.agents.claudeCommand" (path/join (job/root) "test" "e2e" "fixtures" "agent"
                                                 (if process/windows? "claude.cmd" "claude"))}
   {:env {"CODECLOUD_STANDIN_CONFIG" config-file}}])

(defn register-stand-in!
  "Resolves to the registration."
  [editor config-file]
  (p/let [_ (hub-url editor)
          ;; Registering runs claude three times, to find, remove, and add.
          registered (p/loop [attempts 3]
                       (p/let [_ (run-command! (:page editor) "CodeCloud: Connect an Agent" "Register the hub with Claude Code")
                               registered (wait/until #(agent/registration config-file) 45000)]
                         (if (or registered (zero? attempts))
                           registered
                           (p/do (.press (.-keyboard (:page editor)) "Escape")
                                 (p/recur (dec attempts))))))]
    (when-not registered (throw (js/Error. "Connect an Agent never registered the hub")))
    registered))

(defn connect-stand-in!
  "Resolves to an agent's session."
  [editor config-file]
  (p/let [registered (register-stand-in! editor config-file)]
    (agent/connect! registered)))
