(ns claude
  "A stand-in for Claude Code's command line. `mcp get`, `add`, and `remove`
  keep the registration in the file CODECLOUD_STANDIN_CONFIG names; with no
  arguments it connects to the hub."
  (:require ["fs" :as fs]
            [clojure.string :as string]
            [codecloud.e2e.agent :as agent]
            [promesa.core :as p]))

(def config-file (aget (.-env js/process) "CODECLOUD_STANDIN_CONFIG"))

(defn- option-value [arguments option]
  (second (drop-while #(not= option %) arguments)))

(defn- register! [arguments]
  (let [url (first (filter #(re-find #"^https?://" %) arguments))
        token (some-> (option-value arguments "--header") (string/replace #"^Authorization:\s*Bearer\s+" ""))]
    (fs/writeFileSync config-file (js/JSON.stringify (clj->js {:url url :token token})))
    (println "Added HTTP MCP server codecloud")
    0))

(defn- show-registration []
  (if-let [{:keys [url token]} (agent/registration config-file)]
    (do (println (str "codecloud:\n  Type: http\n  URL: " url "\n  Headers:\n    Authorization: Bearer " token))
        0)
    (do (println "No MCP server found with name: codecloud")
        1)))

(defn- run-as-agent []
  (if-let [registered (agent/registration config-file)]
    (p/let [_ (agent/connect! registered)]
      (println "Claude Code (stand-in) connected to CodeCloud's hub")
      ;; Stays connected until the terminal or the driver stops it.
      (js/setInterval (fn []) 60000)
      nil)
    (do (println "The hub is not registered; run Connect an Agent first.")
        1)))

(let [[command subcommand & more :as arguments] (vec *command-line-args*)]
  (p/let [code (cond
                 (and (= "mcp" command) (= "add" subcommand)) (register! more)
                 (and (= "mcp" command) (= "get" subcommand)) (show-registration)
                 (and (= "mcp" command) (= "remove" subcommand)) (do (fs/rmSync config-file #js {:force true}) 0)
                 (empty? arguments) (run-as-agent)
                 :else (do (println (str "The stand-in does not know " (string/join " " arguments))) 1))]
    (when (number? code) (.exit js/process code))))
