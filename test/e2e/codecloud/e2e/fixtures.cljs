(ns codecloud.e2e.fixtures
  "Copies of the fixture projects in the job's folder, each a git
  repository with one commit, so the cloud has history to show."
  (:require ["child_process" :as child-process]
            ["fs" :as fs]
            ["path" :as path]
            [codecloud.e2e.job :as job]))

(defn- git! [directory & arguments]
  (let [outcome (child-process/spawnSync "git" (clj->js arguments)
                                         ;; Git may warn once per file, such as about line endings on Windows.
                                         #js {:cwd directory
                                              :stdio #js ["ignore" "ignore" "pipe"]
                                              :maxBuffer (* 256 1024 1024)
                                              :env (js/Object.assign #js {} js/process.env
                                                                     #js {"GIT_AUTHOR_NAME" "fixture" "GIT_AUTHOR_EMAIL" "fixture@localhost"
                                                                          "GIT_COMMITTER_NAME" "fixture" "GIT_COMMITTER_EMAIL" "fixture@localhost"
                                                                          "GIT_AUTHOR_DATE" "2026-01-05T12:00:00Z"
                                                                          "GIT_COMMITTER_DATE" "2026-01-05T12:00:00Z"})})]
    (when-not (zero? (.-status outcome))
      (throw (js/Error. (str "git " (first arguments) " failed: " (.-stderr outcome)))))))

(defn commit! [directory message]
  (git! directory "add" "-A")
  (git! directory "-c" "commit.gpgsign=false" "commit" "-q" "--allow-empty" "-m" message))

(defn init!
  "Makes `directory` a git repository with one commit of everything in it."
  [directory]
  (git! directory "init" "-q" "-b" "main")
  (commit! directory "fixture"))

(defn copy!
  "Copies the fixture at `source`, relative to the project, into the job's
  folder and returns the copy's path."
  ([source] (copy! source (path/basename source)))
  ([source folder-name]
   (let [target (path/join (job/work-directory) folder-name)]
     (fs/rmSync target #js {:recursive true :force true})
     (fs/cpSync (path/join (job/root) source) target #js {:recursive true})
     (init! target)
     target)))

(defn write! [directory relative-path text]
  (let [file (path/join directory relative-path)]
    (fs/mkdirSync (path/dirname file) #js {:recursive true})
    (fs/writeFileSync file text)))

(defn read-text [directory relative-path]
  (str (fs/readFileSync (path/join directory relative-path) "utf8")))
