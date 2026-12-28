(ns codecloud.agents.cloud-tools
  "The cloud's tools for agents. Each has a namespace under this one,
  giving {:spec :answer :paths-to-read :touched :writes?}."
  (:require [clojure.string :as string]
            [codecloud.agents.cloud-tools.cloud-overview :as cloud-overview]
            [codecloud.agents.cloud-tools.cloud-view :as cloud-view]
            [codecloud.agents.cloud-tools.common :as common]
            [codecloud.agents.cloud-tools.page-details :as page-details]
            [codecloud.agents.cloud-tools.path-between :as path-between]
            [codecloud.agents.cloud-tools.reports :as reports]
            [codecloud.agents.cloud-tools.tours :as tours]
            [codecloud.agents.cloud-tools.uses-of :as uses-of]
            [codecloud.agents.cloud-tools.viewer-focus :as viewer-focus]
            [codecloud.model.source :as source]))

(def ^:private registry
  "In the order the hub lists them. Only :spec and :answer are required."
  [cloud-overview/tool page-details/tool uses-of/tool path-between/tool cloud-view/tool viewer-focus/tool
   tours/guide tours/view tours/reply tours/cards tours/changes
   reports/announce-work reports/point-out reports/coworkers])

(def tools (mapv :spec registry))

(def ^:private tools-by-name
  (into {} (map (juxt #(get-in % [:spec "name"]) identity)) registry))

(defn- announce-tool
  "Asks for less at quieter levels."
  [reporting tool]
  (let [description (if (= :brief reporting)
                      (str "Shows the person the task the agent works on, as a badge on the page where it starts. "
                           "Call it once per task, as the task starts. A subagent leaves it to the agent "
                           "that started it.")
                      (str "Shows the person which file the agent works on and what it intends, as a badge on that "
                           "file's page in the cloud, even while the agent reads with its own tools. Call it on "
                           "starting with a file. A subagent leaves it to the agent that started it."))]
    (-> tool
        (assoc "description" description)
        (update-in ["inputSchema" "properties"] #(apply dissoc % (if (= :brief reporting) ["name" "line"] ["name"]))))))

(defn listed-tools
  "Quieter `reporting` levels leave out the tools agents report with."
  [reporting]
  (let [reporting-tools #{"announce_work" "point_out" "coworkers"}]
    (into []
          (keep (fn [tool]
                  (let [tool-name (get tool "name")]
                    (cond
                      (or (= :full reporting) (not (contains? reporting-tools tool-name))) tool
                      (= :off reporting) nil
                      (= "announce_work" tool-name) (announce-tool reporting tool)
                      (= :brief reporting) nil
                      :else tool))))
          tools)))

(defn tool? [tool-name]
  (contains? tools-by-name tool-name))

(defn writes?
  "Whether it writes in a file it has read, so that only one may at a time."
  [tool-name]
  (boolean (:writes? (tools-by-name tool-name))))

(defn touched-places
  "[{:path :start :end :doing}], one-based. A page read whole has no lines."
  [{:keys [snapshot] :as context} tool-name arguments]
  (when snapshot
    (if-let [touched (:touched (tools-by-name tool-name))]
      (touched context (or arguments {}))
      [])))

(defn- folder-note
  "Says where paths start, when that isn't the first workspace folder."
  [{:keys [root workspace-roots]}]
  (when root
    (let [root (string/replace (source/forward-slashes root) #"/+$" "")
          workspace-root (some-> (first workspace-roots) source/forward-slashes (string/replace #"/+$" ""))
          inside (when workspace-root (common/within-folder workspace-root root))]
      (cond
        (= "" inside) nil
        inside (str "Paths are relative to " inside ", the cloud's folder within the workspace.")
        :else (str "Paths are relative to " root ", the cloud's folder.")))))

(defn paths-to-read
  "Relative paths whose text the answer needs. Those already in the
  context's :texts can name more."
  [{:keys [snapshot] :as context} tool-name arguments]
  (if-let [paths (when snapshot (:paths-to-read (tools-by-name tool-name)))]
    (paths context (or arguments {}))
    []))

(defn answer
  "{:text} or {:error}. Tools that show something also give an :effect."
  [{:keys [snapshot] :as context} tool-name arguments]
  (let [arguments (or arguments {})
        answered (cond
                   (not (tool? tool-name)) {:error (str "The cloud has no tool named " tool-name ".")}
                   (nil? snapshot) {:error "The cloud has not read the codebase yet. Ask again in a moment."}
                   :else ((:answer (tools-by-name tool-name)) context arguments))
        note (folder-note context)]
    (if (and (:text answered) note)
      (update answered :text str "\n\n" note)
      answered)))
