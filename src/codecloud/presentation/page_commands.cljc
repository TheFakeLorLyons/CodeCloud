(ns codecloud.presentation.page-commands
  "Commands run for a page's file: a VS Code command at the caret, or a
  command line in a terminal. They come from the cloud file's :commands,
  from the setting codecloud.pageCommands, and from what the host features,
  such as Calva's and Clay's. Each is {:title :command :args :shell :window}."
  (:require [clojure.string :as string]
            [clojure.walk :as walk]
            [codecloud.presentation.handling :refer [changed send-effect with-notice]]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.windows-state :as windows-state]))

(defn with-variables
  "Fills in ${name}. A string that is one variable takes its value whole.
  nil when a value is missing."
  [template values]
  (let [variable #"\$\{([A-Za-z]+)\}"
        missing? (volatile! false)
        value-of (fn [[_ variable-name]]
                   (let [value (get values variable-name)]
                     (when (nil? value) (vreset! missing? true))
                     value))
        filled (walk/postwalk
                (fn [part]
                  (if (string? part)
                    (if-let [whole (re-matches variable part)]
                      (value-of whole)
                      (string/replace part variable #(str (value-of %))))
                    part))
                template)]
    (when-not @missing? filled)))

(defn command-line [shell {:keys [file relative-file line]}]
  (with-variables shell {"file" (str file) "relativeFile" (str relative-file) "line" (str line)}))

(defn- page-place
  "Counts from one. The caret while editing, else the file's start."
  [{:keys [editing snapshot] :as state} namespace-id]
  (if (and (:path editing) (= namespace-id (:namespace-id editing)))
    (let [[line column] (get-in state [:buffers (:path editing) :caret] [0 0])]
      {:path (:path editing) :line (inc line) :column (inc column)})
    (when-let [file (page/primary-file (get-in snapshot [:namespaces namespace-id]))]
      {:path (:path file) :line 1 :column 1})))

(defn- run-page-command [state {:keys [window] :as page-command} namespace-id]
  (let [closed (assoc state :menu nil)]
    (if-let [place (page-place state namespace-id)]
      (let [run (send-effect :view/run-page-command (merge (dissoc page-command :window) place))]
        (if-let [address (windows-state/web-address window)]
          (update (windows-state/show-web-page closed address) :effects #(into [run] %))
          (changed closed run)))
      (changed closed))))

(defn- pick-page-command [state namespace-id]
  (if-let [place (page-place state namespace-id)]
    (changed (assoc state :menu nil) (send-effect :view/pick-page-command place))
    (changed (assoc state :menu nil))))

(defn listed
  "The cloud file's, then the viewer's own."
  [{:keys [cloud-commands settings]}]
  (concat cloud-commands (:page-commands settings)))

(defn featured-for
  "`place` is a language, :sky, or :folder."
  [state place]
  (into []
        (comp (filter #(contains? (:places %) place)) (map #(select-keys % [:title :command :args])))
        (get-in state [:settings :featured-commands])))

(defn folder-title [title folder]
  (str title " in " (if (string/blank? folder) "root" folder)))

(defn- run-command
  "For no page. With `folder`, its args name that folder."
  [state {:keys [title] :as command} folder]
  (changed (assoc state :menu nil)
           (send-effect :view/run-command (if folder
                                            (assoc command :title (folder-title title folder) :folder folder)
                                            command))))

(defn- page-in-hand
  "The page being edited, else lifted, else under the pointer."
  [{:keys [editing focused-id hovered-id]}]
  (or (:namespace-id editing) focused-id hovered-id))

(defn- pick-command-for-page-in-hand [state]
  (if-let [namespace-id (page-in-hand state)]
    (pick-page-command state namespace-id)
    (changed (with-notice state "Click a page first, then run a command for it."))))

(def handlers
  {:run-page-command run-page-command
   :run-command run-command
   :pick-page-command pick-page-command
   :pick-command-for-page-in-hand pick-command-for-page-in-hand})

(def message-handlers {:host/pick-page-command (fn [state _message] (pick-command-for-page-in-hand state))})
