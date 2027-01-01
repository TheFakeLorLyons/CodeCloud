(ns claude
  "A stand-in for Claude Code's command line. `mcp get`, `add`, and `remove`
  keep the registration in the file CODECLOUD_STANDIN_CONFIG names, for the
  folder they run in alone. As an agent it connects to the hub in
  `--mcp-config`'s file, else to the registered one, and repeats the first
  message it was started with. It takes up a hub registered since with
  /reload-plugins, and ends with /exit, as Claude Code does."
  (:require ["fs" :as fs]
            ["readline" :as readline]
            [clojure.string :as string]
            [codecloud.e2e.agent :as agent]
            [promesa.core :as p]))

(def config-file (aget (.-env js/process) "CODECLOUD_STANDIN_CONFIG"))

(defn- option-value [arguments option]
  (second (drop-while #(not= option %) arguments)))

(defn- registration-here []
  (let [{:keys [folder] :as registered} (agent/registration config-file)]
    (when (= folder (.cwd js/process)) registered)))

(defn- register! [arguments]
  (let [url (first (filter #(re-find #"^https?://" %) arguments))
        token (some-> (option-value arguments "--header") (string/replace #"^Authorization:\s*Bearer\s+" ""))]
    (fs/writeFileSync config-file (js/JSON.stringify (clj->js {:url url :token token :folder (.cwd js/process)})))
    (println "Added HTTP MCP server codecloud")
    0))

(defn- show-registration []
  (if-let [{:keys [url token]} (registration-here)]
    (do (println (str "codecloud:\n  Type: http\n  URL: " url "\n  Headers:\n    Authorization: Bearer " token))
        0)
    (do (println "No MCP server found with name: codecloud")
        1)))

(defn- hub-in-config-file [arguments]
  (when-let [config-path (option-value arguments "--mcp-config")]
    (let [{:keys [url headers]} (-> (js/JSON.parse (fs/readFileSync config-path "utf8"))
                                    (js->clj :keywordize-keys true)
                                    :mcpServers
                                    :codecloud)]
      {:url url :token (some-> (:Authorization headers) (string/replace #"^Bearer\s+" ""))})))

(defn- connect! [session arguments]
  (if-let [hub (or (hub-in-config-file arguments) (registration-here))]
    (p/let [connected (agent/connect! hub)]
      (reset! session connected)
      (println "Claude Code (stand-in) connected to CodeCloud's hub"))
    (println "Claude Code (stand-in) runs without CodeCloud's hub")))

(defn- told! [session arguments line]
  (case (string/trim line)
    "/reload-plugins" (when-not @session (connect! session arguments))
    "/exit" (p/do (some-> @session agent/close!)
                  (.exit js/process 0))
    (println (str "It was told: " line))))

(defn- run-as-agent
  "Until /exit, or until the terminal or the driver stops it."
  [arguments]
  (let [session (atom nil)]
    ;; The name of the program in front, by which CodeCloud knows it.
    (set! (.-title js/process) "claude")
    (p/let [_ (connect! session arguments)]
      (when-not (string/starts-with? (str (first arguments) "--") "--")
        (println (str "It was asked: " (first arguments))))
      (.on (readline/createInterface #js {:input js/process.stdin}) "line" #(told! session arguments %))
      (js/setInterval (fn []) 60000)
      nil)))

(let [[command subcommand & more :as arguments] (vec *command-line-args*)]
  (p/let [code (cond
                 (and (= "mcp" command) (= "add" subcommand)) (register! more)
                 (and (= "mcp" command) (= "get" subcommand)) (show-registration)
                 (and (= "mcp" command) (= "remove" subcommand)) (do (fs/rmSync config-file #js {:force true}) 0)
                 (not= "mcp" command) (run-as-agent arguments)
                 :else (do (println (str "The stand-in does not know " (string/join " " arguments))) 1))]
    (when (number? code) (.exit js/process code))))
