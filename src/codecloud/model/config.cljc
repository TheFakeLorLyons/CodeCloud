(ns codecloud.model.config
  "What a cloud file (*.cld) and deps.edn's :codecloud/config may say, and
  how they combine."
  (:require [clojure.string :as string]
            [codecloud.collections :as collections]
            [codecloud.languages :as languages]
            [codecloud.languages.catalog :as catalog]
            [codecloud.model.complection :as complection]
            [codecloud.model.importance :as importance]
            [codecloud.model.metrics :as metrics]
            [codecloud.model.source :as source]
            [edamame.core :as edamame]))

(def default-config
  "Without :extensions or :languages, every language the catalog knows is read."
  {:include []
   :ignore []
   :views {}
   :flags {}
   :complection {}
   :color-layers {}
   :models []
   :commands []
   :weights importance/default-weights})

(def always-ignored
  "Folders that never hold a project's own source."
  [".git/" "node_modules/" "__pycache__/" ".venv/" ".tox/"])

(def cloud-file-name "codecloud.cld")

(def cloud-file-template
  (string/join
   "\n"
   [";; CodeCloud draws the folder holding this file as a cloud of pages, one"
    ";; for each namespace, module, or script."
    ";; VS Code shows the cloud when this file opens; the command"
    ";; \"CodeCloud: Edit Cloud Settings\" opens it as text."
    ";;"
    ";; Patterns use .gitignore syntax. :include, when given, limits the cloud"
    ";; to matching paths, and :ignore removes paths on top of what git ignores."
    ";; :views names parts of the cloud that each viewer can choose to see:"
    ";;   :views {:ui [\"src/app/ui/\" \"src/app/shared/\"]"
    ";;           :server {:include [\"src/app/server/\"] :ignore [\"**/legacy/\"]}}"
    ";; :flags names things that make code harder to follow. Strings are found"
    ";; anywhere in a definition's text, comments included, and a qualified"
    ";; symbol matches however the file's aliases spell it. Each find counts"
    ";; toward complection, as with"
    ";;   :flags {:todo [\"TODO\" \"FIXME\"] :blocking [Thread/sleep clojure.core.async/<!!]}"
    ";; :complection sets how much of each measurement a definition may have"
    ";; before it counts as complected. The defaults are"
    ";;   :complection {:lines 25 :branches 6 :nesting 7 :asynchronous 1 :state 2}"
    ";; :weights set how much each measurement counts toward a namespace's"
    ";; importance, which by default weighs :functions, :references, and"
    ";; :lines alike."
    ";; :color-layers adds layers to the colors in the arrange panel, each"
    ";; shading pages by a measurement or by how often a flag matches, from"
    ";; one color to another, or coloring the pages its patterns match, as in"
    ";;   :color-layers {:long {:metric :lines :colors [\"green\" \"red\"]}"
    ";;                  :waits {:flag :blocking :colors [\"gray\" \"purple\"]}"
    ";;                  :tests {:patterns [\"test/\"] :color \"pink\"}}"
    ";; CodeCloud reads every language it knows. :languages narrows the cloud"
    ";; to some of them, as with :languages [:clojure :python :shell], and"
    ";; :extensions, when present, lists exactly the file types to read, where"
    ";; a type no language claims becomes a page of plain text."
    ";; C and C++ includes search the folders that compile_commands.json,"
    ";; CMakeLists.txt, Makefiles, and meson.build name, and :include-paths"
    ";; adds more, as with :include-paths [\"include\" \"third_party\"]."
    ";; When files in several places declare the same Clojure namespace, as in a"
    ";; project and its copy, one page has its name and the others go by their"
    ";; paths. The names go to the folder that :main-folder tells, as with"
    ";; :main-folder \"app\"."
    ";; :models stand among the pages: .glb and .gltf files, and Python"
    ";; scripts that build a scene in Blender, as with"
    ";;   :models [\"scene.py\" {:file \"made/hills.glb\" :scale 20 :around? true}]"
    ";; where :scale is how many lines of code are as tall as a meter, when"
    ";; the size it takes by itself doesn't suit, and :around? has the cloud"
    ";; in the middle of the model, not behind it."
    ";; :run names another program to build it with, such as"
    ";;   {:file \"scene.mjs\" :run [\"node\" \"tools/build-scene.mjs\"]}"
    ";; :commands stand in every page's right-click menu. A :shell line runs in"
    ";; a terminal in this folder, with ${file}, ${relativeFile}, and ${line}"
    ";; replaced by the page's place, and a VS Code :command with its :args."
    ";; :window shows the port or web address the command serves."
    "{:ignore [\"out/\" \"target/\" \".shadow-cljs/\" \".cpcache/\"]"
    " :views {}"
    " :flags {:todo [\"TODO\" \"FIXME\" \"HACK\"]}"
    " ;; Take the ;; away to try these. \"CodeCloud: Open the Lighthouse Example\""
    " ;; has both ready to run."
    " ;; :models [\"scene.py\"]"
    " ;; :commands [{:title \"Serve this folder\""
    " ;;             :shell \"python3 -m http.server 8000 --bind 127.0.0.1\""
    " ;;             :window 8000}]"
    " :weights {:functions 1.0"
    "           :references 1.0"
    "           :lines 1.0}}"
    ""]))

(defn read-edn
  "{:value v} or {:error message}. Unknown tags read as their value."
  [text]
  (try
    {:value (edamame/parse-string text {:readers (fn [_tag] identity)
                                        :auto-resolve (fn [alias-name] alias-name)})}
    (catch #?(:clj Exception :cljs :default) error
      {:error (or (ex-message error) (str error))})))

(defn- normalized-extension [extension]
  (-> (str extension)
      string/trim
      (string/replace #"^\." "")
      string/lower-case))

(defn- normalized-folder [folder]
  (-> (string/trim folder)
      source/forward-slashes
      (string/replace #"^(?:\./)+" "")
      (string/replace #"/+$" "")))

(defn- pattern-list? [value]
  (and (sequential? value) (every? string? value)))

(defn- language-list? [value]
  (and (sequential? value) (every? #(or (keyword? %) (symbol? %) (string? %)) value)))

(defn- entry-name
  "nil for a blank name."
  [entry-key]
  (when (or (string? entry-key) (symbol? entry-key) (keyword? entry-key))
    (let [text (name entry-key)]
      (when-not (string/blank? text) text))))

(defn- named
  "Cleans [key value], giving nil without a name or a value that `clean` takes."
  [clean]
  (fn [[entry-key value]]
    (let [text (entry-name entry-key)
          cleaned (clean value)]
      (when (and text cleaned) [text cleaned]))))

(defn- checked
  "{:value :problems}. `clean` gives an entry as it is kept in `kept`, or
  nil for one that isn't valid, which `problem-with` then puts in words."
  [kept entries clean problem-with]
  {:value (into kept (keep clean) entries)
   :problems (into [] (comp (remove clean) (map problem-with)) entries)})

(defn- view-selection
  "A bare vector lists include patterns."
  [view-value]
  (cond
    (pattern-list? view-value) {:include (vec view-value) :ignore []}
    (and (map? view-value)
         (every? #(or (nil? %) (pattern-list? %)) [(:include view-value) (:ignore view-value)]))
    {:include (vec (:include view-value)) :ignore (vec (:ignore view-value))}))

(defn- flag-patterns [flag-value]
  (when (and (sequential? flag-value) (every? #(or (string? %) (symbol? %)) flag-value))
    {:text (vec (distinct (remove string/blank? (filter string? flag-value))))
     :symbols (vec (distinct (map str (filter symbol? flag-value))))}))

(defn- valid-weight? [[weight-key weight-value]]
  (and (contains? metrics/measurements weight-key)
       (number? weight-value)
       (not (neg? weight-value))))

(defn- valid-limit? [[measurement amount]]
  (and (contains? complection/default-thresholds measurement)
       (number? amount)
       (not (neg? amount))))

(def ^:private color-layer-measurements (conj (set (keys metrics/measurements)) :importance))

(def color-names #{"red" "orange" "yellow" "green" "teal" "blue" "purple" "pink" "brown" "gray"})

(defn- color-text? [value]
  (and (string? value)
       (or (contains? color-names (string/lower-case value))
           (some? (re-matches #"#[0-9a-fA-F]{6}" value)))))

(defn- color-layer-entry
  "[key layer]. The layer has :metric and :colors [low high], or :patterns
  and :colors [color]. A flag's metric is [:flag name]."
  [[layer-key {:keys [label metric flag colors patterns color] :as entry}]]
  (let [layer-name (entry-name layer-key)
        layer {:key (keyword "cloud" layer-name) :label (or label layer-name)}
        ramp? (and (sequential? colors) (= 2 (count colors)) (every? color-text? colors))
        shown-by (cond
                   (and (contains? color-layer-measurements metric) ramp?) {:metric metric :colors (vec colors)}
                   (and (entry-name flag) ramp?) {:metric [:flag (entry-name flag)] :colors (vec colors)}
                   (and (pattern-list? patterns) (seq patterns) (color-text? color)) {:patterns (vec patterns) :colors [color]})]
    (when (and (map? entry) layer-name (string? (:label layer)) shown-by)
      [(:key layer) (merge layer shown-by)])))

(defn- model-entry
  "{:file :run :scale :around?}, or nil when it isn't valid. A name alone is
  its file."
  [entry]
  (let [{:keys [file run scale around?] :as described} (if (string? entry) {:file entry} entry)]
    (when (and (map? described) (string? file) (not (string/blank? file))
               (or (nil? run) (and (sequential? run) (seq run) (every? string? run)))
               (or (nil? scale) (and (number? scale) (pos? scale))))
      (cond-> {:file (normalized-folder file)}
        run (assoc :run (vec run))
        scale (assoc :scale scale)
        around? (assoc :around? true)))))

(defn command-entry
  "{:title :window} with :command and :args, or with :shell. nil without a
  title and something to run."
  [entry]
  (when (map? entry)
    (let [{:keys [title command shell window]} (update-vals (select-keys entry [:title :command :shell :window]) collections/trimmed)]
      (when (and title (or command shell))
        (cond-> {:title title}
          command (merge {:command command} (select-keys entry [:args]))
          (not command) (assoc :shell shell)
          window (assoc :window window))))))

(def ^:private entry-rules
  "Each entry's :valid?, its :problem when not, and :clean, which gives
  {:value :problems}."
  [{:key :include
    :valid? pattern-list?
    :problem ":include must be a vector of pattern strings."
    :clean (fn [include] {:value (vec include)})}
   {:key :ignore
    :valid? pattern-list?
    :problem ":ignore must be a vector of pattern strings."
    :clean (fn [ignore] {:value (vec ignore)})}
   {:key :views
    :valid? map?
    :problem ":views must be a map from a view's name to its patterns."
    :clean (fn [views]
             (checked {} views (named view-selection)
                      (fn [[view-key]]
                        (str "The view " (pr-str view-key) " needs a name and a vector of patterns, or a map with "
                             ":include and :ignore vectors."))))}
   {:key :flags
    :valid? map?
    :problem ":flags must be a map from a flag's name to the strings and symbols it finds."
    :clean (fn [flags]
             (checked {} flags (named flag-patterns)
                      (fn [[flag-key]]
                        (str "The flag " (pr-str flag-key) " needs a name and a vector of strings to find in the text "
                             "or symbols to find in the code."))))}
   {:key :complection
    :valid? map?
    :problem ":complection must be a map such as {:lines 40 :branches 8}."
    :clean (fn [limits]
             {:value (into {} (filter valid-limit?) limits)
              :problems (when-not (every? valid-limit? limits)
                          [(str ":complection accepts non-negative numbers for "
                                (collections/spoken-list (map str (keys complection/default-thresholds))) ".")])})}
   {:key :weights
    :valid? map?
    :problem ":weights must be a map such as {:functions 1.0}."
    :clean (fn [weights]
             {:value (into {} (filter valid-weight?) weights)
              :problems (when-not (every? valid-weight? weights)
                          [(str ":weights accepts non-negative numbers for "
                                (collections/spoken-list (map str (sort (keys metrics/measurements)))) ".")])})}
   {:key :extensions
    :valid? pattern-list?
    :problem ":extensions must be a vector of strings such as [\"clj\" \"cljs\"]."
    :clean (fn [extensions] {:value (mapv normalized-extension extensions)})}
   {:key :include-paths
    :valid? pattern-list?
    :problem ":include-paths must be a vector of folders such as [\"include\"]."
    :clean (fn [folders] {:value (mapv normalized-folder folders)})}
   {:key :main-folder
    :valid? #(and (string? %) (not (string/blank? (normalized-folder %))))
    :problem ":main-folder must be the path of a folder such as \"app\"."
    :clean (fn [folder] {:value (normalized-folder folder)})}
   {:key :color-layers
    :valid? map?
    :problem ":color-layers must be a map from a layer's name to its :metric or :flag with :colors, or :patterns and :color."
    :clean (fn [layers]
             (checked {} layers color-layer-entry
                      (fn [[layer-key]]
                        (str "The color layer " (pr-str layer-key) " needs :metric, one of "
                             (collections/spoken-list (map str (sort color-layer-measurements)))
                             ", or :flag naming one of :flags, with :colors [low high], or :patterns with a"
                             " :color. The named colors are "
                             (collections/spoken-list (sort color-names)) ", and #rrggbb names any other."))))}
   {:key :models
    :valid? sequential?
    :problem ":models must be a vector of files such as [\"scene.py\" \"made/hills.glb\"]."
    :clean (fn [models]
             (checked [] models model-entry
                      #(str "The model " (pr-str %) " needs a file's path, or a map with its :file, a positive :scale, "
                            "and :run as a vector of strings.")))}
   {:key :commands
    :valid? sequential?
    :problem ":commands must be a vector of maps such as {:title \"Run the tests\" :shell \"npm test\"}."
    :clean (fn [commands]
             (checked [] commands command-entry
                      #(str "The command " (pr-str %) " needs a :title, and a line to run as its :shell or a VS Code :command.")))}
   {:key :languages
    :valid? language-list?
    :problem ":languages must be a vector of language names such as [:clojure :python]."
    :clean (fn [language-names]
             (let [unknown (remove catalog/language-named language-names)]
               {:value (vec (distinct (keep catalog/language-named language-names)))
                :problems (when (seq unknown)
                            [(str "CodeCloud does not know the language "
                                  (collections/spoken-list (map pr-str unknown))
                                  ". It knows "
                                  (collections/spoken-list (map (comp str :id) catalog/kinds)) ".")])}))}])

(defn validate
  "{:config cleaned :problems [text]}. Each problem names a value that was
  dropped, and why."
  [raw-config]
  (if-not (map? raw-config)
    {:config {} :problems ["The configuration is not a map, so CodeCloud used its defaults."]}
    (reduce (fn [{:keys [config problems]} {entry-key :key :keys [valid? problem clean]}]
              (let [value (get raw-config entry-key)]
                (cond
                  (nil? value) {:config config :problems problems}
                  (not (valid? value)) {:config config :problems (conj problems problem)}
                  :else (let [{cleaned :value part-problems :problems} (clean value)]
                          {:config (assoc config entry-key cleaned)
                           :problems (into problems part-problems)}))))
            {:config {} :problems []}
            entry-rules)))

(defn cloud-file-config [text]
  (if (string/blank? text)
    {:config {} :problems []}
    (let [{:keys [value error]} (read-edn text)]
      (if error
        {:config {} :problems [(str "The cloud file could not be read: " error)]}
        (validate value)))))

(defn deps-edn-config [text]
  (let [{:keys [value error]} (read-edn text)]
    (cond
      error {:config {} :problems [(str "deps.edn could not be read: " error)]}
      (and (map? value) (contains? value :codecloud/config))
      (update (validate (:codecloud/config value)) :problems
              (fn [problems] (mapv #(str "In deps.edn :codecloud/config, " %) problems)))
      :else {:config {} :problems []})))

(defn combine
  "Lowest precedence first. Ignore lists add up and maps merge."
  [& configs]
  (let [merged-maps #{:weights :views :flags :complection :color-layers}]
    (reduce (fn [combined config]
              (reduce-kv (fn [inner entry-key value]
                           (cond
                             (= :ignore entry-key) (update inner :ignore #(vec (distinct (concat % value))))
                             (contains? merged-maps entry-key) (update inner entry-key merge value)
                             :else (assoc inner entry-key value)))
                         combined
                         config))
            default-config
            configs)))

(defn color-layer-specs [config]
  (vec (sort-by (comp name :key) (vals (:color-layers config)))))

(defn source-path-predicate
  "By name only. Files without an extension and manifests pass, since their
  text decides."
  [config]
  (let [listed-extensions (some-> (:extensions config) set)
        wanted-languages (some-> (:languages config) set)
        language-wanted? (fn [language]
                           (or (nil? wanted-languages) (nil? language)
                               (contains? wanted-languages (:id language))))]
    (fn [path]
      (let [language (catalog/language-by-name path)]
        (cond
          (contains? languages/manifest-readers (source/file-name path)) true
          (contains? catalog/generated-file-names (source/file-name path)) false
          listed-extensions
          (and (contains? listed-extensions (source/file-extension path))
               (language-wanted? language))
          language (language-wanted? language)
          :else (catalog/extensionless? path))))))

(defn language-wanted? [config language-id]
  (or (nil? (:languages config))
      (= :plain language-id)
      (contains? (set (:languages config)) language-id)))

(defn read-extensions
  "For history and file watching."
  [config]
  (or (:extensions config)
      (let [wanted (some-> (:languages config) set)]
        (vec (sort (mapcat :extensions (filter #(or (nil? wanted) (contains? wanted (:id %)))
                                               (catalog/known-kinds))))))))

(defn- view-key-text [view-label]
  (if (re-matches #"[A-Za-z][A-Za-z0-9_\-.]*" view-label)
    (str ":" view-label)
    (pr-str view-label)))

(defn- selection-text [{:keys [include ignore]}]
  (str "{"
       (string/join " " (cond-> []
                          (seq include) (conj (str ":include " (pr-str (vec include))))
                          (seq ignore) (conj (str ":ignore " (pr-str (vec ignore))))))
       "}"))

(defn view-edit
  "The change to the cloud file's text that saves a view, as {:span :text},
  the span [line column end-line end-column] from zero. A view that has the
  name already gives way, and :replaced? is true. Else {:error message}."
  [text view-label selection]
  (let [{:keys [value error]} (read-edn text)
        views (when (map? value) (:views value))
        ;; Of a name there as a keyword and as a string, the last counts.
        taken (when (map? views) (last (filter #(= view-label (entry-name (key %))) views)))
        entry (str (view-key-text view-label) " " (selection-text selection))]
    (cond
      error {:error (str "The cloud file could not be read: " error)}
      (not (map? value)) {:error "The cloud file must hold a map before views can be saved into it."}
      (and (some? views) (not (map? views))) {:error "The cloud file's :views is not a map, so the view could not be added."}
      (and taken (not (coll? (val taken)))) {:error (str "The view called " (pr-str view-label) " in the cloud file is neither a map nor a vector, so it could not be replaced.")}
      taken (let [{:keys [row col end-row end-col]} (meta (val taken))]
              {:span [(dec row) (dec col) (dec end-row) (dec end-col)] :text (selection-text selection) :replaced? true})
      :else
      (let [{:keys [col end-row end-col]} (meta (or views value))
            before-brace [(dec end-row) (- end-col 2)]
            new-line (str "\n" (apply str (repeat col " ")))]
        {:span (into before-brace before-brace)
         :text (cond
                 (nil? views) (str new-line ":views {" entry "}")
                 (empty? views) entry
                 :else (str new-line entry))}))))
