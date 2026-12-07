(ns codecloud.e2e.prepare
  "What a run sets up once before its jobs: the builds, the package, and
  VSCodium with CodeCloud installed, cached between runs."
  (:require ["fs" :as fs]
            ["os" :as os]
            ["path" :as path]
            ["playwright$default" :as playwright]
            [clojure.string :as string]
            [codecloud.e2e.process :as process]
            [promesa.core :as p]))

(def vscodium-version
  "Pinned, so a run never changes under the drivers."
  "1.143.17232")

(defn cache-directory []
  (let [directory (or (aget (.-env js/process) "CODECLOUD_E2E_CACHE")
                      (if process/windows?
                        (path/join (or (aget (.-env js/process) "LOCALAPPDATA") (os/homedir)) "codecloud-e2e")
                        (path/join (os/homedir) ".cache" "codecloud-e2e")))]
    (fs/mkdirSync directory #js {:recursive true})
    directory))

(defn- step! [log-file command arguments options]
  (p/let [{:keys [code]} (process/run command arguments (merge {:log-file log-file :timeout-seconds 1800} options))]
    (when-not (zero? code)
      (throw (js/Error. (str (string/join " " (cons command arguments)) " failed; see " log-file))))))

(defn- clojure!
  "The Clojure CLI installs as a PowerShell command on Windows."
  [log-file root arguments]
  (if process/windows?
    (step! log-file "powershell" ["-NoProfile" "-Command" (string/join " " (cons "clojure" arguments))] {:cwd root})
    (step! log-file "clojure" arguments {:cwd root})))

(defn build! [log-file root tasks]
  (if (seq tasks)
    (clojure! log-file root (into ["-M:build"] tasks))
    (p/resolved nil)))

(defn package!
  "Packages the extension, whose prepublish step builds the release, and
  resolves to the .vsix."
  [log-file root run-directory]
  (let [vsix (path/join run-directory "codecloud-e2e.vsix")]
    (p/let [_ (step! log-file "npx" ["vsce" "package" "--out" vsix] {:cwd root})]
      vsix)))

(defn- vscodium-layout []
  (let [version vscodium-version
        mac-cli ["VSCodium.app" "Contents" "Resources" "app" "bin" "codium"]]
    (case (str js/process.platform "-" js/process.arch)
      "linux-x64" {:archive (str "VSCodium-linux-x64-" version ".tar.gz") :program ["codium"] :cli ["bin" "codium"]}
      "linux-arm64" {:archive (str "VSCodium-linux-arm64-" version ".tar.gz") :program ["codium"] :cli ["bin" "codium"]}
      "win32-x64" {:archive (str "VSCodium-win32-x64-" version ".zip") :program ["VSCodium.exe"] :cli ["bin" "codium.cmd"]}
      "darwin-arm64" {:archive (str "VSCodium-darwin-arm64-" version ".zip") :program :mac-app :cli mac-cli}
      "darwin-x64" {:archive (str "VSCodium-darwin-x64-" version ".zip") :program :mac-app :cli mac-cli}
      (throw (js/Error. (str "No VSCodium build for " js/process.platform " " js/process.arch
                             "; name a VS Code with --vscode"))))))

(defn- program-path [directory program]
  (if (= :mac-app program)
    (let [binaries (path/join directory "VSCodium.app" "Contents" "MacOS")]
      (path/join binaries (first (fs/readdirSync binaries))))
    (apply path/join directory program)))

(defn- download!
  "curl ships on every platform the suite runs on and honors proxies."
  [log-file url target]
  (p/let [partial-file (str target ".part")
          _ (step! log-file "curl" ["-fsSL" "--retry" "3" "-o" partial-file url] {})]
    (fs/renameSync partial-file target)))

(defn vscodium!
  "VSCodium unpacked in the cache, fetched once, resolving to {:program :cli}."
  [log-file]
  (let [{:keys [archive program cli]} (vscodium-layout)
        directory (path/join (cache-directory) (str "vscodium-" vscodium-version))
        done-marker (path/join directory ".unpacked")
        layout {:program (fn [] (program-path directory program)) :cli (apply path/join directory cli)}]
    (if (fs/existsSync done-marker)
      (p/resolved (update layout :program #(%)))
      (p/let [archive-file (path/join (cache-directory) archive)
              _ (when-not (fs/existsSync archive-file)
                  (download! log-file (str "https://github.com/VSCodium/vscodium/releases/download/"
                                           vscodium-version "/" archive)
                             archive-file))
              _ (fs/rmSync directory #js {:recursive true :force true})
              _ (fs/mkdirSync directory #js {:recursive true})
              ;; The tar of Windows and macOS unpacks zip archives too.
              _ (step! log-file "tar" [(if (string/ends-with? archive ".zip") "-xf" "-xzf") archive-file "-C" directory] {})
              _ (fs/writeFileSync done-marker vscodium-version)
              _ (fs/rmSync archive-file #js {:force true})]
        (update layout :program #(%))))))

(defn browsers!
  "Installs the Chromium Playwright drives; a failure leaves the run to the
  browsers already there."
  [log-file root]
  (.catch (step! log-file js/process.execPath [(path/join root "node_modules" "playwright" "cli.js") "install" "chromium"]
                 {:cwd root})
          (fn [_error]
            (println (str "Playwright could not install Chromium; see " log-file)))))

(def ^:private gpu-switch-sets
  "Chromium's switches for drawing with a GPU, tried in order. Linux's
  drivers answer through different graphics backends."
  (let [enabled ["--ignore-gpu-blocklist" "--enable-gpu"]]
    (if (= "linux" js/process.platform)
      [enabled (conj enabled "--use-angle=gl-egl") (conj enabled "--use-angle=vulkan" "--enable-features=Vulkan")]
      [enabled])))

(defn- renderer
  "What WebGL names as its renderer in a Chromium started with `switches`,
  or nil when that Chromium would not start or draw."
  [switches]
  (let [renderer-expression "(() => {
    const gl = document.createElement('canvas').getContext('webgl');
    const info = gl && gl.getExtension('WEBGL_debug_renderer_info');
    return gl ? gl.getParameter(info ? info.UNMASKED_RENDERER_WEBGL : gl.RENDERER) : null;
  })()"]
    (p/let [browser (.catch (.launch (.-chromium playwright) (clj->js {:headless true :channel "chromium" :args switches}))
                            (constantly nil))
            named (when browser
                    (.catch (p/let [page (.newPage browser)] (.evaluate page renderer-expression)) (constantly nil)))
            _ (when browser (.close browser))]
      named)))

(defn gpu
  "The first of the platform's GPU switch sets whose Chromium draws with
  hardware, as {:switches :renderer}, or nil when each draws in software,
  as on a machine without a GPU."
  []
  (let [software? #(or (nil? %) (re-find #"(?i)swiftshader|llvmpipe|softpipe|software|basic render" %))]
    (p/loop [untried gpu-switch-sets]
      (when-let [switches (first untried)]
        (p/let [named (renderer switches)]
          (if (software? named)
            (p/recur (rest untried))
            {:switches switches :renderer named}))))))

(defn stand-in-runnable!
  "A copy made by hand may lose the stand-in's executable mark."
  [root]
  (when-not process/windows?
    (fs/chmodSync (path/join root "test" "e2e" "fixtures" "agent" "claude") "755")))

(defn install-extension!
  "Installs `vsix` into a fresh extensions folder, which every VS Code job
  copies, and resolves to the folder."
  [log-file cli vsix extensions-directory]
  (let [user-directory (str extensions-directory "-user")]
    (fs/rmSync extensions-directory #js {:recursive true :force true})
    (p/let [_ (step! log-file cli ["--install-extension" vsix
                                   "--extensions-dir" extensions-directory
                                   "--user-data-dir" user-directory]
                     {})
            _ (process/delete! user-directory)]
      extensions-directory)))
