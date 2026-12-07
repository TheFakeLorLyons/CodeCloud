(ns codecloud.e2e.job
  "The environment the runner gives each job."
  (:require ["fs" :as fs]
            ["path" :as path]
            [clojure.string :as string]))

(defn setting [variable]
  (aget (.-env js/process) variable))

(defn root []
  (or (setting "CODECLOUD_E2E_ROOT") (js/process.cwd)))

(defn work-directory
  "The job's own folder, which the runner deletes afterwards unless --keep."
  []
  (let [directory (or (setting "CODECLOUD_E2E_WORK") (path/join (js/process.cwd) "out" "e2e" "scratch"))]
    (fs/mkdirSync directory #js {:recursive true})
    directory))

(defn shots-directory []
  (or (setting "CODECLOUD_E2E_SHOTS") (work-directory)))

(defn gpu-switches
  "Chromium's switches for the GPU the runner found, none when the run
  draws in software."
  []
  (remove string/blank? (string/split (or (setting "CODECLOUD_E2E_GPU") "") #" ")))

(defn gpu? []
  (boolean (seq (gpu-switches))))

(defn headed? []
  (= "1" (setting "CODECLOUD_E2E_HEADED")))

(defn scale
  "Pixels per CSS pixel; 1 keeps software drawing cheap."
  []
  (js/Number (or (setting "CODECLOUD_E2E_SCALE") 1)))
