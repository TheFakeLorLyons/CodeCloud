(ns codecloud.model.makers
  "Programs that make a model from code. Each stays open to build again
  whenever its code is saved. `runners/README.md` says what CodeCloud asks
  of one, and a cloud file can name its own as a model's :run."
  (:require [clojure.string :as string]
            [codecloud.model.source :as source]))

(def ^:private makers
  "Those that need no :run, by the files they take. :runner stands for the
  path of the runner's file, and :usual-places are by Node's platform names,
  each with one * at most."
  [{:maker-name "Blender"
    :extensions #{"py"}
    :setting "blenderPath"
    :program "blender"
    :usual-places {"darwin" "/Applications/Blender.app/Contents/MacOS/Blender"
                   "win32" "C:/Program Files/Blender Foundation/*/blender.exe"}
    :runner "blender.py"
    :arguments ["--background" "--factory-startup" "--threads" "2" "--python" :runner "--"]}])

(defn model-file?
  "It needs no maker."
  [path]
  (contains? #{"glb" "gltf"} (source/file-extension path)))

(defn maker-of
  "For {:file :run}, or nil when no program is known for the file."
  [{:keys [file run]}]
  (if (seq run)
    {:maker-name (first run) :program (first run) :arguments (vec (rest run))}
    (some #(when (contains? (:extensions %) (source/file-extension file)) %) makers)))

(defn code?
  "Whether the file is of the script's own kind."
  [script path]
  (= (source/file-extension script) (source/file-extension path)))

(defn after-build
  "What later saves are held against: `last-build` brought up to date with
  the answer to the next. :times-read is {path time}, a time of nil being
  one the program didn't say."
  [last-build {:keys [read problem path]}]
  (let [times-read (if (map? read) read (zipmap read (repeat nil)))]
    ;; One that failed may not have come to all of its files.
    {:times-read (cond->> times-read
                   problem (merge (:times-read last-build) (when path {path nil})))
     :failed? (some? problem)}))

(defn news?
  "Whether the last build lacks a save of the file at `path`: one that it
  read before, or one beside the script that the next may read. A build that
  failed may have missed a file from any folder below. `saved-at` gives the
  time of a path's last save."
  [script {:keys [times-read failed?]} path saved-at]
  (if-let [[_path time-read] (find times-read path)]
    (or (nil? time-read) (not= time-read (saved-at path)))
    (let [folder (source/directory-of script)
          changed-folder (source/directory-of path)]
      (and (code? script path)
           (or (= folder changed-folder)
               (and failed? (or (= "" folder) (string/starts-with? changed-folder (str folder "/")))))))))

(defn command
  "[program & arguments] to build the script at `script-path` as the model at
  `model-path`."
  [{:keys [program arguments]} {:keys [runner-path folder script-path model-path]}]
  (-> [program]
      (into (map #(if (= :runner %) runner-path %)) arguments)
      (conj folder script-path model-path)))
