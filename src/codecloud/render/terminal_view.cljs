(ns codecloud.render.terminal-view
  "An xterm.js terminal in VS Code's terminal colors. Every key goes to the
  program except a few VS Code keeps, such as its command palette."
  (:require ["@xterm/addon-fit" :refer [FitAddon]]
            ["@xterm/xterm" :refer [Terminal]]
            [clojure.string :as string]
            [codecloud.render.dom :as dom]))

(def ^:private theme-colors
  "Each of xterm.js's keys with VS Code's CSS variables to try, and VS
  Code's dark color for pages outside it."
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

(defn theme []
  (let [^js style (js/getComputedStyle (.-documentElement js/document))
        color-of (fn [variables fallback]
                   (or (some #(not-empty (string/trim (.getPropertyValue style %))) variables) fallback))]
    (clj->js (into {} (map (fn [[theme-key variables fallback]] [theme-key (color-of variables fallback)])) theme-colors))))

(defn- for-vscode?
  "The command palette, Quick Open, and the panel."
  [^js event]
  (let [command? (or (.-ctrlKey event) (.-metaKey event))
        typed (string/lower-case (or (.-key event) ""))]
    (or (= "f1" typed)
        (and command? (= "p" typed))
        (and command? (= "`" typed)))))

(defn- copying?
  "Ctrl+C or Ctrl+Shift+C, Cmd+C on macOS, while text is selected."
  [^js event]
  (and (or (.-ctrlKey event) (.-metaKey event)) (= "c" (string/lower-case (or (.-key event) "")))))

(defn- pasting?
  "Ctrl+V, Ctrl+Shift+V, or Shift+Insert, Cmd+V on macOS. The text arrives
  as the browser's paste event."
  [^js event]
  (let [typed (string/lower-case (or (.-key event) ""))]
    (or (and (or (.-ctrlKey event) (.-metaKey event)) (= "v" typed))
        (and (.-shiftKey event) (= "insert" typed)))))

(defn- answer-key
  "False passes the key on to the page and VS Code."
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
  "`on-resize` takes columns and rows. `font` is {:family :size}."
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
              :on-resize on-resize
              :shown (atom {:font [font 1] :opened? false :size nil})}]
    (.loadAddon terminal fit)
    (.attachCustomKeyEventHandler terminal #(answer-key terminal %))
    (.onData terminal on-input)
    view))

(defn- fit!
  "Reports a size that changed."
  [{:keys [^js host ^js terminal ^js fit on-resize shown]}]
  (when (and (:opened? @shown) (.-isConnected host) (pos? (.-clientWidth host)) (pos? (.-clientHeight host)))
    (when-let [^js proposed (.proposeDimensions fit)]
      (let [columns (.-cols proposed)
            rows (.-rows proposed)]
        (when (and (pos? columns) (pos? rows))
          (dom/on-change! shown :size [columns rows]
                          (fn []
                            (.resize terminal columns rows)
                            (on-resize columns rows))))))))

(defn- open!
  "Waits until its element is in the page, where it can measure characters."
  [{:keys [^js host ^js terminal shown] :as view}]
  (when (and (not (:opened? @shown)) (.-isConnected host))
    (swap! shown assoc :opened? true)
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
  "Redraws, since it drew nothing while elsewhere."
  [{:keys [^js terminal] :as view}]
  (open! view)
  (fit! view)
  (.refresh terminal 0 (dec (.-rows terminal))))

(defn write!
  "Calls `done!` once drawn."
  [{:keys [^js terminal]} data done!]
  (.write terminal data done!))

(defn reset-screen!
  "The scrollback too, before output is replayed."
  [{:keys [^js terminal]}]
  (.reset terminal))

(defn clear!
  "Keeps the line with the cursor, as VS Code's Clear Terminal does."
  [{:keys [^js terminal]}]
  (.clear terminal))

(defn paste!
  "Into the prompt of the program running, for the person to send."
  [{:keys [^js terminal] :as view} text]
  (open! view)
  (.paste terminal text)
  (.focus terminal))

(defn set-font! [{:keys [^js terminal shown] :as view} {:keys [family size] :as font} zoom]
  (dom/on-change! shown :font [font zoom]
                  (fn []
                    (set! (.. terminal -options -fontFamily) family)
                    (set! (.. terminal -options -fontSize) (js/Math.round (* size zoom)))
                    (fit! view))))

(defn set-theme! [{:keys [^js terminal]}]
  (set! (.. terminal -options -theme) (theme)))

(defn focus! [{:keys [^js terminal]}]
  (.focus terminal))

(defn dispose! [{:keys [^js terminal]}]
  (.dispose terminal))
