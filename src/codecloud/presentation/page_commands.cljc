(ns codecloud.presentation.page-commands
  "Commands a page runs for its file: a VS Code command with the file in the
  editor at the caret, so editor commands such as Calva's work, or a command
  line in a terminal. codecloud.pageCommands lists those every page offers,
  and the commands the host features for a page's language or the sky,
  such as Calva's and Clay's, come ahead of the whole palette."
  (:require [clojure.string :as string]
            [clojure.walk :as walk]
            [codecloud.presentation.handling :refer [changed send-effect with-notice]]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.windows-state :as windows-state]))

(defn- trimmed-text [value]
  (when (some? value)
    (let [text (string/trim (str value))]
      (when (seq text) text))))

(defn from-setting
  "One codecloud.pageCommands entry, a map with string keys, as {:title
  :command :args :shell :window}, or nil without a title and a command. A
  window's address may be a bare port on this computer."
  [entry]
  (when (map? entry)
    (let [title (trimmed-text (get entry "title"))
          command (trimmed-text (get entry "command"))
          shell (trimmed-text (get entry "shell"))
          window (some-> (trimmed-text (get entry "window")) windows-state/web-address)]
      (when (and title (or command shell))
        (cond-> {:title title}
          command (assoc :command command)
          (and command (contains? entry "args")) (assoc :args (get entry "args"))
          (and shell (not command)) (assoc :shell shell)
          window (assoc :window window))))))

(defn with-variables
  "`template`, a command line or a command's args, with each ${name} in its
  strings put in from `values`, a map from name to value. A string that is
  one variable alone takes the value whole. Nil when a variable used has no
  value, so a caller can run the command without its args."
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

(defn command-line
  "Command line `shell` with ${file}, ${relativeFile}, and ${line} put in
  from `place`, {:file :relative-file :line}."
  [shell {:keys [file relative-file line]}]
  (with-variables shell {"file" (str file) "relativeFile" (str relative-file) "line" (str line)}))

(defn- page-place
  "The file and caret, counted from one, a command for page
  `namespace-id` runs at: the caret while the page is being edited, else
  the start of the page's file."
  [{:keys [editing snapshot] :as state} namespace-id]
  (if (and (:path editing) (= namespace-id (:namespace-id editing)))
    (let [[line column] (get-in state [:buffers (:path editing) :caret] [0 0])]
      {:path (:path editing) :line (inc line) :column (inc column)})
    (when-let [file (page/primary-file (get-in snapshot [:namespaces namespace-id]))]
      {:path (:path file) :line 1 :column 1})))

(defn- run-page-command
  "Asks the host to run the page command at `index` for page
  `namespace-id`, and shows its window, if it names one."
  [state index namespace-id]
  (let [page-command (get-in state [:settings :page-commands index])
        place (page-place state namespace-id)
        closed (assoc state :menu nil)]
    (if (and page-command place)
      (let [run (send-effect :view/run-page-command (merge (dissoc page-command :window) place))]
        (if-let [address (:window page-command)]
          (update (windows-state/show-web-page closed address) :effects #(into [run] %))
          (changed closed run)))
      (changed closed))))

(defn- pick-page-command
  "Asks the host to offer every command extensions contribute, and to run
  the one picked for page `namespace-id`."
  [state namespace-id]
  (if-let [place (page-place state namespace-id)]
    (changed (assoc state :menu nil) (send-effect :view/pick-page-command place))
    (changed (assoc state :menu nil))))

(defn featured-for
  "The featured commands `place` offers, a page's language, :sky, or
  :folder, each {:title :command} and :args where its args name a folder."
  [state place]
  (into []
        (comp (filter #(contains? (:places %) place)) (map #(select-keys % [:title :command :args])))
        (get-in state [:settings :featured-commands])))

(defn folder-title
  "A featured command's title naming the folder it runs in, the cloud's
  own folder being its root."
  [title folder]
  (str title " in " (if (string/blank? folder) "root" folder)))

(defn- run-featured-command
  "Asks the host to run featured `command` for page `namespace-id`, as a
  page command runs, or for no file at all without a page."
  [state {:keys [title command]} namespace-id]
  (let [closed (assoc state :menu nil)]
    (if namespace-id
      (if-let [place (page-place state namespace-id)]
        (changed closed (send-effect :view/run-page-command (merge {:title title :command command} place)))
        (changed closed))
      (changed closed (send-effect :view/run-command {:title title :command command})))))

(defn- run-folder-command
  "Asks the host to run featured `command` with its args filled in for
  `folder`, a path within the cloud, \"\" for its root."
  [state {:keys [title command args]} folder]
  (changed (assoc state :menu nil)
           (send-effect :view/run-command {:title (folder-title title folder) :command command :args args :folder folder})))

(defn- page-in-hand
  "The page a command runs for when none was right-clicked: the page
  being edited, else the one brought closer, else the one under the
  pointer."
  [{:keys [editing focused-id hovered-id]}]
  (or (:namespace-id editing) focused-id hovered-id))

(defn- pick-command-for-page-in-hand
  "Offers the commands to run for the page in hand, or says to click a
  page first."
  [state]
  (if-let [namespace-id (page-in-hand state)]
    (pick-page-command state namespace-id)
    (changed (with-notice state "Click a page first, then run a command for it."))))

(def handlers
  {:run-page-command run-page-command
   :run-featured-command run-featured-command
   :run-folder-command run-folder-command
   :pick-page-command pick-page-command
   :pick-command-for-page-in-hand pick-command-for-page-in-hand})

(def message-handlers
  "Handlers of the host's page command messages, by type."
  {:host/pick-page-command (fn [state _message] (pick-command-for-page-in-hand state))})
