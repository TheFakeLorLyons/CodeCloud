(ns codecloud.harness.main
  "The view in a browser, for tests. Loads a bundle from node dist/cli.js
  bundle and plays the host. Scripts use the hooks in
  codecloud.harness.hooks."
  (:require [clojure.string :as string]
            [codecloud.harness.agents :as agents]
            [codecloud.harness.codebase :as codebase]
            [codecloud.harness.common :as common]
            [codecloud.harness.editing]
            [codecloud.harness.hooks :as hooks]
            [codecloud.harness.intents :as intents]
            [codecloud.harness.repl]
            [codecloud.harness.shells]
            [codecloud.harness.tours :as tours]
            [codecloud.harness.windows]
            [codecloud.model.source :as source]
            [codecloud.presentation.code-colors :as code-colors]
            [codecloud.presentation.environments :as environments]
            [codecloud.presentation.switches :as switches]
            [codecloud.render.app :as app]))

(defn- layers-parameter []
  (when-let [named (common/query-parameter "color")]
    (into [] (comp (remove #(contains? #{"" "none"} %)) (map keyword)) (string/split named #","))))

(def ^:private sample-theme
  "Made up."
  {:theme-id "Harness Night"
   :dark? true
   :colors {"editor.background" "#141a24" "editor.foreground" "#d8dee9" "editorLineNumber.foreground" "#5c6a80"}
   :token-colors [{"scope" "comment" "settings" {"foreground" "#7f8ea3" "fontStyle" "italic"}}
                  {"scope" "string" "settings" {"foreground" "#a3d9a5"}}
                  {"scope" "keyword" "settings" {"foreground" "#f0a3c8"}}
                  {"scope" "constant" "settings" {"foreground" "#ffc58a"}}
                  {"scope" "entity.name.function" "settings" {"foreground" "#8ecbff" "fontStyle" "bold"}}
                  {"scope" "support.type" "settings" {"foreground" "#9fe3dc"}}]
   :bracket-pairs? true})

(def ^:private demo-spaces
  "For spaces=demo."
  [{"name" "Greenhouse" "layout" "room" "light" "day" "folders" "discs"
    "walls" {"color" "#dbe9d3" "pattern" "grid" "patternColor" "#9dbb94"}
    "floor" {"color" "#6d5a45" "pattern" "checks" "patternColor" "#5b4a39"}
    "ceiling" {"color" "#f1f7ef" "pattern" "grid" "patternColor" "#c3d6bf"}
    "lamps" "#fffbe8" "haze" "#cfe0c8"}
   {"name" "Gallery" "layout" "maze" "light" "day"
    "walls" {"color" "#f4f2ee" "pattern" "plain"}
    "floor" {"color" "#b9a58a" "pattern" "tiles" "patternColor" "#a48f74" "patternScale" 2}
    "ceiling" {"color" "#fbfaf7" "pattern" "grid" "patternColor" "#e2ded6"}
    "lamps" "#ffffff" "haze" "#e8e4dc"}])

(def ^:private demo-commands
  "For commands=demo, from VS Code's settings and from the cloud file."
  (when (= "demo" (common/query-parameter "commands"))
    {:settings [{:title "Clay: show this file"
                 :command "calva.runCustomREPLCommand"
                 :args {:snippet "(scicloj.clay.v2.api/make! {:source-path \"$file\"})"}
                 :window "8765/test-resources/windows/page.html"}]
     :cloud-file [{:title "Note the place" :shell "echo ${relativeFile}:${line}"}]}))

(def ^:private featured-commands
  "As Calva and Calva Power Tools would have."
  [{:title "Calva: Load/Evaluate Current File and its Requires/Dependencies" :command "calva.loadFile"
    :places #{:clojure}}
   {:title "Calva Power Tools: Clay Make File" :command "calva-power-tools.clayMakeFile" :places #{:clojure}}
   {:title "Calva: Start a Project REPL and Connect (aka Jack-In)" :command "calva.jackIn" :places #{:sky :folder}
    :args {:connectSequence {:projectType "${projectType}" :projectRootPath ["${folder}"]}}}])

(defn- init-message
  "From the query string and what this browser remembers."
  [bundle]
  (let [spaces (environments/spaces-from-setting (when (= "demo" (common/query-parameter "spaces")) demo-spaces))]
    (merge (into {}
                 (map (juxt identity common/remembered))
                 (into [:simple-color :view-filter :color-overrides :windows :grid :shown-ignored
                        :repl-geometry :left-repl-geometry :dock :left-dock :board-split :tour-places]
                       (keys switches/starting)))
           {:type :host/init
            :intents intents/intents
            :editor-languages (:editor-languages bundle)
            :settings {:zoom-out-threshold 150
                       :editor-colors? (or (= "on" (common/query-parameter "editor-colors")) (true? (common/remembered :editor-colors?)))
                       :definition-preview? (not (or (= "off" (common/query-parameter "preview")) (false? (common/remembered :definition-preview?))))
                       :toolbar-colors (case (common/query-parameter "toolbar")
                                         "plain" :plain
                                         "white" {"all" "#ffffff"}
                                         (or (common/remembered :toolbar-colors) :colored))
                       :page-commands (:settings demo-commands)
                       :featured-commands featured-commands}
            :theme-kind (if (= "light" (common/query-parameter "theme")) :light :dark)
            :sky-mode (environments/chosen-id (or (common/query-parameter "sky") (some-> (common/remembered :sky-mode) name) "auto") spaces)
            :spaces spaces
            :display-mode (keyword (or (common/query-parameter "display") "code"))
            :arrangement (or (some-> (common/query-parameter "arrange") keyword) (common/remembered :arrangement))
            :header-mode (or (some-> (common/query-parameter "headers") keyword) (common/remembered :header-mode))
            :color-layers (or (layers-parameter) (common/remembered :color-layers))
            :totals-open? (or (= "open" (common/query-parameter "totals")) (common/remembered :totals-open?))
            :spread (or (some-> (common/query-parameter "spread") js/parseFloat) (common/remembered :spread))
            :cloud-name (:root-name bundle)
            :editor-font {:family nil :size 14 :line-height 0}
            :sessions []})))

(defn- tabs-message [bundle]
  (let [listed 2
        file-paths (take listed (sort (map :path (apply concat (vals (:sources bundle))))))]
    {:type :host/tabs
     :tabs (into (vec (map-indexed (fn [index file-path]
                                     {:label (source/file-name file-path) :path file-path :active? (zero? index)
                                      :text? true})
                                   file-paths))
                 [{:label "guide.md" :path "guide.md" :window {:kind :markdown :source "guide.md"}}
                  {:label "settings.json" :path "/home/harness/.config/Code/User/settings.json"}])}))

(defmethod common/answer! :view/open-beside [_bundle {:keys [path line]} _deliver!]
  (common/show-toast! (str "VS Code opens " path " at line " line " here.")))

(defmethod common/answer! :view/ready [bundle _message deliver!]
  (deliver! (init-message bundle))
  (deliver! (tabs-message bundle))
  (deliver! (tours/tours-message))
  (reset! agents/present-agents (into []
                                      (comp (remove #(contains? #{"" "off"} %))
                                            (map (fn [agent-name] {:name agent-name :since (js/Date.now)})))
                                      (string/split (or (common/query-parameter "agents") "") #",")))
  (deliver! (agents/agents-message))
  (deliver! (agents/model-message))
  (when (= "demo" (common/query-parameter "presence"))
    (reset! agents/acted-presence (agents/demo-presence (js/Date.now)))
    (common/later! deliver! 700 (agents/presence-message)))
  (common/later! deliver! 40 {:type :host/editor-colors :code-colors (code-colors/theme-colors sample-theme)})
  (deliver! {:type :host/views :views (:views bundle {}) :color-layers (:color-layers bundle [])
             :models (:models bundle [])
             :commands (:cloud-file demo-commands)})
  (deliver! {:type :host/status :message "Reading the codebase" :progress 0.6})
  (common/later! deliver! 150 {:type :host/history :commits (:commits bundle) :available? (boolean (seq (:commits bundle)))})
  (codebase/snapshot-later! deliver! 200 (codebase/working-snapshot bundle))
  (common/later! deliver! 260 {:type :host/status :message nil})
  (when-let [arrival (common/query-parameter "arrive")]
    (let [[path line] (string/split arrival #":")
          arrival-delay (or (some-> (common/query-parameter "arrive-after") (js/parseInt 10)) 1600)]
      (common/later! deliver! arrival-delay {:type :host/arrive :path path :line (js/parseInt line 10) :text-scale 0.67}))))

(defmethod common/answer! :view/open-location [_bundle {:keys [path line]} _deliver!]
  (common/show-toast! (str "The extension would open " path " at line " line ".")))

(defmethod common/answer! :view/save-view [_bundle message _deliver!]
  (common/show-toast! (str "The extension would save the view " (pr-str (:name message)) " in the cloud file.")))

(defmethod common/answer! :view/save-preference [bundle {preference :key :keys [value]} deliver!]
  (try (.setItem js/localStorage (str "codecloud:" (name preference)) (pr-str value))
       (catch :default _error nil))
  (when (= :shown-ignored preference)
    (codebase/snapshot-later! deliver! 300 (codebase/working-snapshot bundle))))

(defmethod common/answer! :view/focus [_bundle message _deliver!]
  ;; Tests read the latest report from the window.
  (set! (.-codecloudFocus js/window) (pr-str (dissoc message :protocol/version))))

(defmethod common/answer! :view/reveal-tab [_bundle {:keys [path]} _deliver!]
  (common/show-toast! (str "The extension would show " path " in its VS Code tab.")))

(defmethod common/answer! :view/run-page-command [_bundle {:keys [title command shell path line column]} _deliver!]
  (common/show-toast! (str "The extension would run " title ", " (or command shell) ", for " path " at " line ":" column ".")))

(defmethod common/answer! :view/run-command [_bundle {:keys [title command]} _deliver!]
  (common/show-toast! (str "The extension would run " title ", " command ".")))

(defmethod common/answer! :view/pick-page-command [_bundle {:keys [path line]} _deliver!]
  (common/show-toast! (str "The extension would offer every command to run for " path " at line " line ".")))

(defn- harness-transport []
  (let [handlers (atom [])
        deliver! (fn [reply] (doseq [handler @handlers] (handler reply)))
        bundle (codebase/load-bundle)
        most-remembered 200]
    {:subscribe! (fn [handler] (swap! handlers conj handler))
     :send! (fn [message]
              (swap! hooks/sent-types #(vec (take-last most-remembered (conj % (:type message)))))
              (.then bundle (fn [loaded] (common/answer! loaded message deliver!))))
     :deliver! deliver!
     :view-state nil}))

(defn init! []
  (let [transport (harness-transport)]
    (app/start! (js/document.getElementById "codecloud") transport #(hooks/expose! % transport))))

(init!)
