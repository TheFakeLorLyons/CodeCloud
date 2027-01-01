(ns codecloud.protocol
  "Messages between the view and its host, maps with a :type sent as strings."
  (:require #?(:clj [clojure.edn :as edn]
               :cljs [codecloud.packed :as packed])))

(def message-types
  "Every message, with its direction and what it carries."
  {:view/ready "view to host: the view loaded and can receive data"
   :view/select-snapshot "view to host: show :snapshot-id, a commit hash or :working-tree, and read :next-id ahead; with :whole? true, the view lost track of the snapshots it holds"
   :view/request-sources "view to host: send the source files of :namespaces, each {:namespace-id :source-key}, in :snapshot-id"
   :view/open-location "view to host: open :path, or :uri for a place in no file on disk, at :line and :column in a text editor, as it was at the commit :snapshot-id when given"
   :view/edit "view to host: in :path, replace :replaced at :range, [line column end-line end-column] from zero, with :text; :revision numbers the view's edits and :epoch the text they build on"
   :view/save "view to host: save :path"
   :view/save-preference "view to host: remember :key with :value for this viewer"
   :view/save-view "view to host: save a view called :name with :selection in the cloud file, in place of one that has the name"
   :view/log "view to host: write :message to the extension's output channel"
   :view/repl-connect "view to host: connect REPL tab :tab to the nREPL server at :host and :port, or without a :port to the one a port file in the cloud's folder or a folder above names, or with :via :calva join Calva's own REPL"
   :view/repl-disconnect "view to host: close REPL tab :tab's connection"
   :view/repl-eval "view to host: evaluate :code in REPL tab :tab as request :id in namespace :ns, read from :path at :line and :column, counted from one; with a :path, a namespace the REPL lacks loads from that file's ns form first"
   :view/repl-load-file "view to host: load :path into REPL tab :tab as request :id, its text being :code"
   :view/repl-load-files "view to host: load the files at :paths into REPL tab :tab, in order, as request :id"
   :view/repl-interrupt "view to host: stop every evaluation REPL tab :tab still runs"
   :view/repl-close "view to host: tab :tab closed; close its connection, or let go of its terminal"
   :view/shell-open "view to host: open shell tab :tab, a shell in a pseudoterminal, or one joined to the open VS Code terminal :terminal names; with :start-agent? true, the shell starts Claude Code, with the text :prompt when given"
   :view/copy "view to host: put :text on the clipboard"
   :view/shell-run "view to host: run :command in shell tab :tab's terminal as request :id"
   :view/shell-input "view to host: type :text and Enter into shell tab :tab's terminal, as input for the command running there"
   :view/shell-interrupt "view to host: press Ctrl+C in shell tab :tab's terminal"
   :view/pty-input "view to host: type :data, keys pressed in shell tab :tab's terminal, into its pseudoterminal"
   :view/pty-resize "view to host: shell tab :tab's terminal now has :columns and :rows"
   :view/pty-ack "view to host: shell tab :tab's terminal drew :characters more of its output"
   :view/list-terminals "view to host: send the terminals VS Code has open"
   :view/focus "view to host: what the viewer is looking at: the :snapshot-id and :snapshot-label shown, the :lifted page or :lifted-folder, :editing with the edited page's :namespace-id and :path and the caret's :line, :column, :anchor-line, and :anchor-column counted from zero, the :in-view page ids largest first, the :view-filter, the :visible-count, and the :arrangement"
   :view/connect-agent "view to host: offer the ways to connect an agent to the agent hub; Claude Code started from them has :prompt as its first message, and :running is one in a shell tab that isn't connected, {:agent :tab}"
   :view/connect-running "view to host: connect the agent called :agent that runs in shell tab :tab"
   :view/agents-reporting "view to host: agents report at :level, one of codecloud.agents.tools/reporting-levels"
   :view/agents-wavescope-bands "view to host: agents get :bands of wavescope's view around a line, one of codecloud.agents.tools/wavescope-bands"
   :view/listen-on-tours "view to host: agents that give a tour wait for what the viewer does on it by themselves, when :listen?"
   :view/dismiss-pin "view to host: take away the pin an agent set, :pin-id"
   :view/assistant-ask "view to host: ask the model chosen :text, in a new conversation when :afresh?"
   :view/assistant-stop "view to host: stop the model's work"
   :view/assistant-model "view to host: offer the models that can give tours and the ways to add or remove a provider"
   :view/format "view to host: format :text, the view's text of :path in :language at :revision and :epoch, with the editor's formatter: lines :start-line to :end-line, counted from zero, or the whole file without them"
   :view/new-file "view to host: ask for the name of a new file in :directory, relative to the cloud's folder, and make it"
   :view/window-open "view to host: load window :id, a :kind window, one of :web, :html, :markdown, :notebook, :pdf, :image, and :model, on :source, a web address or a path relative to the cloud's folder, and keep it current; a :model is a glTF file, or a script that a program makes one of"
   :view/window-close "view to host: window :id closed, so stop keeping it current"
   :view/window-pick-file "view to host: ask for a file from the cloud's folder to show in a window"
   :view/reveal-tab "view to host: show the file at :path, relative to the cloud's folder or absolute, in VS Code, in the tab already showing it when one is"
   :view/window-reveal "view to host: open the :source of a :kind window in VS Code, or a web page in the browser"
   :view/run-page-command "view to host: run VS Code's :command with :args, or the command line :shell in a terminal, for the file :path, relative to the cloud's folder, its caret at :line and :column, counted from one; :title names it"
   :view/pick-page-command "view to host: offer every command extensions contribute, and run the one picked for the file :path at :line and :column, as :view/run-page-command runs one"
   :view/run-command "view to host: run VS Code's :command, for no file, as the command palette runs it; :title names it"
   :view/list-ignored "view to host: list what the cloud leaves out inside the folder :path, ending in a slash, or \"\" for the cloud's folder"
   :view/open-tour "view to host: read the tour at :path, relative to the cloud's folder, and send it again whenever its file changes"
   :view/close-tour "view to host: the tour ended, so save what its slide changed and stop following its file"
   :view/leave-slide "view to host: the tour went on to another slide, so save what this one changed"
   :view/pick "view to host: on the tour's cards called :titles, :picked was picked, one of :accept, :modify, and :reject, or an option's label, so give the files the new words of the change it stands for, or for :reject the old ones; when that was picked by typing in it, the view has made it already in the file at :path of :typing, with :text as its :revision over :epoch, and :by-agent? is true for changes the agent may make at once, which the host tells of, unless they are in the files already"
   :view/undo-picks "view to host: take back what was picked on the tour's cards called :titles, with the changes it made"
   :view/say "view to host: on the tour's card called :title, the person said :text, :after as many of the card's :replies"
   :view/new-tour "view to host: ask what a new tour is about, and make it, about the file at :path when there is one"
   :view/add-to-tour "view to host: ask for a tour, or for the title of a new one, and add the slide :card to it, for the person to write on"
   :view/review-changes "view to host: write a tour of what changed since the last commit in the files at :paths, or in all of them without it, and open it"
   :view/open-beside "view to host: open the file at :path, relative to the cloud's folder, beside the cloud, at :line"
   :view/caught-up "view to host: all that came before :host/catch-up is done"
   :view/ask "view to host: answer question :id about :intent, one of intents, with :arguments; :host/answer carries the answer"
   :host/init "host to view: settings, theme, editor font, remembered preferences, the :sessions, the REPL and shell tabs the host keeps, the :intents it answers, and the :editor-languages its editor knows beyond the catalog, each {:id :label :extensions :file-names :line-comment}"
   :host/catch-up "host to view: answer with :view/caught-up"
   :host/answer "host to view: the :value answering question :id, or nil where the host cannot help"
   :host/views "host to view: the cloud file's named :views, its :color-layers, its :models, each {:file :run :scale :around?}, and its :commands, each {:title :command :args :shell :window}"
   :host/snapshot "host to view: a snapshot to draw"
   :host/snapshot-unread "host to view: commit :snapshot-id could not be read"
   :host/snapshot-patch "host to view: a snapshot to draw, as its difference from the one the view holds with the :id and :time of :base: the pages :removed, and of each page :changed, as of the snapshot itself, the :parts that differ and the keys :lost"
   :host/history "host to view: commits that can be viewed as :commits"
   :host/sources "host to view: :entries of {:source-key :namespace-id :files}, each file with :path, :language, and :text"
   :host/status "host to view: progress :message, or nil when idle"
   :host/theme "host to view: the editor theme changed to :theme-kind"
   :host/editor-colors "host to view: the editor theme's :code-colors for both skies, or nil when its files cannot be read"
   :host/arrive "host to view: the viewer zoomed out of :path at :line; start there"
   :host/shown "host to view: the cloud's panel came back into view"
   :host/edited "host to view: edit :revision of :path applied, leaving text with :content-key, and whether the file is :dirty?"
   :host/document "host to view: :path holds :text with :content-key, after an edit that could not apply or a change from elsewhere; later edits build on :epoch"
   :host/dirty "host to view: whether :path has unsaved changes"
   :host/notice "host to view: a :message worth showing, such as configuration problems"
   :host/repl-status "host to view: REPL tab :tab's connection :status, one of :connecting, :connected, :disconnected, and :failed, with its :port, a :message saying what happened, and :via :calva for a tab joined to Calva's REPL"
   :host/repl-output "host to view: part of the answer to request :id in REPL tab :tab, holding :out or :err text, a printed :value with its :ns, an :ex class, a :note on what the host did for it, or :status words, done among them in the last part; or the :input Calva evaluated from elsewhere, opening a request of its own"
   :host/shell-status "host to view: shell tab :tab's :status, one of :starting, :ready, :running, :closed, and :failed, with the shell's :label, its :cwd, a :message, and :terminal? true for a shell in a pseudoterminal, which the view shows as a terminal"
   :host/pty-output "host to view: :data the shell of tab :tab wrote to its pseudoterminal, escape sequences and all; with :replay? true, the latest output again after the view reloaded, drawn on a cleared terminal"
   :host/start-agent "host to view: open a shell tab that starts Claude Code, with :prompt as its first message when there is one"
   :host/shell-output "host to view: output :text of request :id in shell tab :tab, a :note about it, the :command when it was typed in VS Code's own terminal, and at its end :done? with the :exit-code and the new :cwd"
   :host/terminals "host to view: the :terminals VS Code has open with a shell behind them, each {:id :name}, and whether Calva is installed, as :calva?"
   :host/evaluate "host to view: evaluate code from a file open in a VS Code editor through the REPL tab that evaluates, as request :id: the :scope, the :code, the file's :path and :namespace-id, the :namespace-name, and the :line and :column where the code starts, counted from one"
   :host/agents "host to view: whether the agent hub is :serving?, its :url, the :agents present, each {:name :since}, how much agents are :reporting, the :wavescope-bands they get, whether they :listen-on-tours? by themselves, and a :problem when it could not start"
   :host/agent-launched "host to view: a command run at :at in the terminal :terminal, for shell tab :tab when a tab's shell ran it, starts the agent the hub calls :agent once it connects, so the cloud follows that agent"
   :host/agent-ended "host to view: shell tab :tab is back at its prompt or closed, so the agent started in it, if any, has ended"
   :host/hub-command "host to view: put :text in the prompt of the agent called :agent in shell tab :tab, for the person to send, after which it connects; :at is the time"
   :host/follow-an-agent "host to view: follow the agent that connected last, or the next to connect"
   :host/presence "host to view: where agents work: the :agents, each {:id :name :initials :hue :place :doing :intent :reads :changes :present? :parent :since :last-at}, with its :place {:path :line}, its :reads {:path :start :end :at}, and its :changes {:path :start :end :added :removed :at :credited?}, and the :pins, each {:id :agent-id :path :line :note :at}; paths are relative to the cloud's folder, lines count from one, and a read or change of a whole file has no lines"
   :host/formatted "host to view: :text, the formatted text of :path at :revision and :epoch"
   :host/created "host to view: the new file at :path is made, the caret to go to :line and :column, counted from zero"
   :host/diagnostics "host to view: the problems VS Code knows of in the cloud's files, :files mapping each path to its problems, each {:line :column :end-line :end-column :severity :message :source :code}, lines and columns counted from zero and :severity one of :error, :warning, :information, and :hint"
   :host/tours "host to view: the tours found in the cloud's folder, as their :paths, relative to it"
   :host/tour "host to view: give the :tour at :path as codecloud.model.tour reads it, or show it as its file is now, with the file's :problems, each {:line :message}, in place of the :tour when it has any, with :answers and :made as :host/answers has them, and :documents, as :host/document has them, for files it names that the cloud leaves out"
   :host/answers "host to view: how the cards of the tour at :path stand: the :answers, {title {:picked :said}}, and for changes made since it was opened, where they are, as :made, {title spots} with spots from codecloud.model.change"
   :host/tour-invitation "host to view: a tour has appeared at :path, with its :title and :slide-count"
   :host/window "host to view: what window :id shows at :version, a :url to load, which for a page the host renders, Markdown or a notebook, comes with its body's :html and :body-class for a page already open to take in place, or Markdown :text the host could not render, with the :base-url its images sit under, or :waiting saying what it waits for, or an :error saying why it shows nothing"
   :host/tabs "host to view: the files VS Code's editor tabs show, as :tabs, each {:label :path :active? :text?}, :text? true for a text editor's tab, :path relative to the cloud's folder when inside it, with the :window that shows the file when a window can"
   :host/open-window "host to view: open a :kind window on :source, as :view/window-open names them"
   :host/pick-page-command "host to view: offer the commands to run for the page in hand, the one being edited, brought closer, or under the pointer"
   :host/ignored "host to view: the :entries, each {:path :folder? :reason}, that the cloud leaves out inside :path, the :reason :git, :cloud, or :type, with :more counting those not listed"
   :host/assistant "host to view: the name of the :model chosen to give tours, nil when there is none, whether it is :running?, and what it :said last"})

(def intents
  "What the view may ask its host. Symbol lines count from one, as
  definitions' do, and other lines and columns from zero."
  {:file-symbols "the symbols of the file at :path, each {:name :kind :line :end-line}"
   :semantic-tokens "the semantic tokens of the file at :path, each [line column length type modifiers]"
   :syntax-tokens "the tokens the editor's grammar for :language gives the file at :path, each [line column length kind] for one of the cloud's token kinds"
   :hover "what the editor shows for the name at :path, :line, and :column, as {:html}"
   :definition "where the name at :path, :line, and :column is defined, as {:path :line :column}"
   :references "where the name at :path, :line, and :column is used, each {:path :line :column}"})

(defn encode [message]
  (let [protocol-version 2]
    (#?(:clj pr-str :cljs packed/write) (assoc message :protocol/version protocol-version))))

(defn decode
  "nil when the text isn't a message."
  [text]
  (try
    (let [message #?(:clj (edn/read-string text)
                     :cljs (packed/read text))]
      (when (and (map? message) (keyword? (:type message)))
        message))
    (catch #?(:clj Exception :cljs :default) _error
      nil)))

(defn message [message-type fields]
  {:pre [(contains? message-types message-type)
         (or (not= :view/ask message-type) (contains? intents (:intent fields)))]}
  (assoc fields :type message-type))
