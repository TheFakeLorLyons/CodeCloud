(ns codecloud.render.terminal-view
  "An xterm.js terminal for a shell in a pseudoterminal. Every key goes to
  the program except the few VS Code keeps, such as its command palette. It
  takes VS Code's terminal colors and reports its size."
  (:require ["@xterm/addon-fit" :refer [FitAddon]]
            ["@xterm/xterm" :refer [Terminal]]
            [clojure.string :as string]
            [codecloud.render.dom :as dom]))

(def ^:private theme-colors
  "xterm.js's theme keys, each with the color variables of VS Code's theme
  that a webview sees, tried in turn, and the color VS Code's dark theme
  gives it, for a page outside VS Code."
  [["background" ["--vscode-terminal-background" "--vscode-panel-background" "--vscode-editor-background"] "#181818"]
   ["foreground" ["--vscode-terminal-foreground" "--vscode-editor-foreground"] "#cccccc"]
   ["cursor" ["--vscode-terminalCursor-foreground" "--vscode-terminal-foreground" "--vscode-editor-foreground"] "#cccccc"]
   ["cursorAccent" ["--vscode-terminalCursor-background" "--vscode-terminal-background" "--vscode-editor-background"] "#181818"]
   ["selectionBackground" ["--vscode-terminal-selectionBackground" "--vscode-editor-selectionBackground"] "#264f78"]
   ["black" ["--vscode-terminal-ansiBlack"] "#000000"]
   ["red" ["--vscode-terminal-ansiRed"] "#cd3131"]
   ["green" ["--vscode-terminal-ansiGreen"] "#0dbc79"]
   ["yellow" ["--vscode-terminal-ansiYellow"] "#e5e510"]
   ["blue" ["--vscode-terminal-ansiBlue"] "#2472c8"]
   ["magenta" ["--vscode-terminal-ansiMagenta"] "#bc3fbc"]
   ["cyan" ["--vscode-terminal-ansiCyan"] "#12a8cd"]
   ["white" ["--vscode-terminal-ansiWhite"] "#e5e5e5"]
   ["brightBlack" ["--vscode-terminal-ansiBrightBlack"] "#666666"]
   ["brightRed" ["--vscode-terminal-ansiBrightRed"] "#f14c4c"]
   ["brightGreen" ["--vscode-terminal-ansiBrightGreen"] "#23d18b"]
   ["brightYellow" ["--vscode-terminal-ansiBrightYellow"] "#f5f543"]
   ["brightBlue" ["--vscode-terminal-ansiBrightBlue"] "#3b8eea"]
   ["brightMagenta" ["--vscode-terminal-ansiBrightMagenta"] "#d670d6"]
   ["brightCyan" ["--vscode-terminal-ansiBrightCyan"] "#29b8db"]
   ["brightWhite" ["--vscode-terminal-ansiBrightWhite"] "#e5e5e5"]])

(defn theme
  "The colors of VS Code's terminal as xterm.js takes them."
  []
  (let [^js style (js/getComputedStyle (.-documentElement js/document))
        color-of (fn [variables fallback]
                   (or (some #(not-empty (string/trim (.getPropertyValue style %))) variables) fallback))]
    (clj->js (into {} (map (fn [[theme-key variables fallback]] [theme-key (color-of variables fallback)])) theme-colors))))

(defn- for-vscode?
  "True for the keys VS Code keeps from its terminal for itself, which the
  terminal lets pass: the command palette, Quick Open, and showing or
  hiding the panel."
  [^js event]
  (let [command? (or (.-ctrlKey event) (.-metaKey event))
        typed (string/lower-case (or (.-key event) ""))]
    (or (= "f1" typed)
        (and command? (= "p" typed))
        (and command? (= "`" typed)))))

(defn- copying?
  "True for a key that copies while text is selected: Ctrl+C or
  Ctrl+Shift+C, Cmd+C on a Mac."
  [^js event]
  (and (or (.-ctrlKey event) (.-metaKey event)) (= "c" (string/lower-case (or (.-key event) "")))))

(defn- pasting?
  "True for a key that pastes: Ctrl+V or Ctrl+Shift+V, Cmd+V on a Mac, or
  Shift+Insert. The paste itself arrives as the browser's paste event,
  which the terminal types in."
  [^js event]
  (let [typed (string/lower-case (or (.-key event) ""))]
    (or (and (or (.-ctrlKey event) (.-metaKey event)) (= "v" typed))
        (and (.-shiftKey event) (= "insert" typed)))))

(defn- answer-key
  "Whether the terminal takes a key: a copy with text selected puts the
  text on the clipboard instead, and pasting and the keys VS Code keeps
  pass to the page, so VS Code's own copy, paste, and commands run."
  [^js terminal ^js event]
  (cond
    (not= "keydown" (.-type event)) true
    (and (copying? event) (.hasSelection terminal))
    (do (some-> js/navigator .-clipboard (.writeText (.getSelection terminal)) (.catch (fn [_error] nil)))
        false)
    (pasting? event) false
    (for-vscode? event) false
    :else true))

(defn create
  "A terminal for one shell, not yet drawn. `on-input` takes what the
  keys type, and `on-resize` the columns and rows each time they change.
  `font` is {:family :size}."
  [{:keys [on-input on-resize font]}]
  (let [^js host (dom/element [:div.terminal-host])
        scrollback-lines 5000
        ^js terminal (Terminal. #js {:fontFamily (:family font)
                                     :fontSize (:size font)
                                     :scrollback scrollback-lines
                                     :cursorBlink true
                                     :theme (theme)})
        ^js fit (FitAddon.)
        view {:host host
              :terminal terminal
              :fit fit
              :font (atom font)
              :zoom (atom 1)
              :opened? (atom false)
              :size (atom nil)
              :on-resize on-resize}]
    (.loadAddon terminal fit)
    (.attachCustomKeyEventHandler terminal #(answer-key terminal %))
    (.onData terminal on-input)
    view))

(defn fit!
  "Fits the terminal's columns and rows to its element, once the element
  shows, and reports a size that changed."
  [{:keys [^js host ^js terminal ^js fit size on-resize opened?]}]
  (when (and @opened? (.-isConnected host) (pos? (.-clientWidth host)) (pos? (.-clientHeight host)))
    (when-let [^js proposed (.proposeDimensions fit)]
      (let [columns (.-cols proposed)
            rows (.-rows proposed)]
        (when (and (pos? columns) (pos? rows) (not= [columns rows] @size))
          (.resize terminal columns rows)
          (reset! size [columns rows])
          (on-resize columns rows))))))

(defn- open!
  "Draws the terminal into its element the first time the element stands
  in the page, where it can measure its characters, and fits it whenever
  the element changes size."
  [{:keys [^js host ^js terminal opened?] :as view}]
  (when (and (not @opened?) (.-isConnected host))
    (reset! opened? true)
    (.open terminal host)
    (let [pending (atom false)]
      (.observe (js/ResizeObserver. (fn []
                                      (when-not @pending
                                        (reset! pending true)
                                        (js/requestAnimationFrame (fn []
                                                                    (reset! pending false)
                                                                    (fit! view))))))
                host))))

(defn shown!
  "Brings the terminal up to date once its element stands in the page:
  drawn, fitted, and redrawn, since it drew nothing while elsewhere."
  [{:keys [^js terminal] :as view}]
  (open! view)
  (fit! view)
  (.refresh terminal 0 (dec (.-rows terminal))))

(defn write!
  "Writes program output to the terminal, calling `done!` once drawn."
  [{:keys [^js terminal]} data done!]
  (.write terminal data done!))

(defn reset-screen!
  "Clears the terminal and its scrollback, as before output replayed
  after the view reloads."
  [{:keys [^js terminal]}]
  (.reset terminal))

(defn clear!
  "Clears the scrollback and the screen but the line with the cursor, as
  VS Code's Clear Terminal does."
  [{:keys [^js terminal]}]
  (.clear terminal))

(defn set-font!
  "Draws the terminal in `font`, {:family :size}, magnified by `zoom`, and
  fits it again when either changed."
  [{:keys [^js terminal font] :as view} new-font zoom]
  (let [wanted [new-font zoom]]
    (when (not= wanted [@font @(:zoom view)])
      (reset! font new-font)
      (reset! (:zoom view) zoom)
      (set! (.. terminal -options -fontFamily) (:family new-font))
      (set! (.. terminal -options -fontSize) (js/Math.round (* (:size new-font) zoom)))
      (fit! view))))

(defn set-theme!
  "Takes VS Code's terminal colors again, as after its theme changed."
  [{:keys [^js terminal]}]
  (set! (.. terminal -options -theme) (theme)))

(defn focus! [{:keys [^js terminal]}]
  (.focus terminal))

(defn focused?
  [{:keys [^js host]}]
  (boolean (some-> (.-activeElement js/document) (#(.contains host %)))))

(defn dispose! [{:keys [^js terminal]}]
  (.dispose terminal))
