(ns codecloud.e2e.many-files
  "A generated folder of 20000 files, or as many as CODECLOUD_E2E_MANY_FILES
  names, in Clojure, JavaScript, and Python, with a tenth of them under
  node_modules, which CodeCloud always ignores."
  (:require ["fs" :as fs]
            ["os" :as os]
            ["path" :as path]
            [clojure.string :as string]
            [codecloud.e2e.check :as check]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.fixtures :as fixtures]
            [codecloud.e2e.job :as job]
            [codecloud.e2e.process :as process]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(def analyzed-limit 6000)

(def file-count
  (or (some-> (job/setting "CODECLOUD_E2E_MANY_FILES") (js/parseInt 10)) 20000))

(defn- padded [number]
  (.padStart (str number) 6 "0"))

(defn- flat-unit [index]
  (let [unit-name #(str "flat.unit-" (padded %))
        requires-previous? (pos? (mod index 4))]
    [(str "flat/unit_" (padded index) ".clj")
     (str "(ns " (unit-name index)
          (when requires-previous? (str "\n  (:require [" (unit-name (dec index)) " :as previous])"))
          ")\n\n(defn value [] " (if requires-previous? "(inc (previous/value))" "0") ")\n")]))

(defn- grouped-file [index]
  (let [group-size 100
        group (str "group_" (padded (quot index group-size)))
        part (str "part_" (padded (mod index group-size)))
        stem (str "src/" group "/" part)]
    (case (mod index 3)
      0 [(str stem ".clj") (str "(ns " (string/replace (str group "." part) "_" "-") ")\n\n(def value " index ")\n")]
      1 [(str stem ".js") (str "export const value = " index ";\n")]
      [(str stem ".py") (str "def value():\n    return " index "\n")])))

(def ^:private source-files
  (delay (let [flat-count (quot (* file-count 15) 100)
               grouped-count (- file-count flat-count (quot file-count 10))]
           (into (mapv flat-unit (range flat-count)) (map grouped-file) (range grouped-count)))))

(defn- package-files []
  (for [index (range (quot file-count 10))]
    [(str "node_modules/package_" (padded index) "/index.js") (str "module.exports = " index ";\n")]))

(defn skipped-count []
  (max 0 (- (count @source-files) analyzed-limit)))

(defn expected-pages
  "{language-label count} of the pages a cloud of the folder holds, the
  first analyzed-limit source files in path order."
  []
  (let [label-of {"clj" "Clojure" "js" "JavaScript" "py" "Python"}]
    (frequencies (map #(label-of (last (string/split % #"\.")))
                      (take analyzed-limit (sort (map first @source-files)))))))

(defn write-project!
  "Writes the folder outside any repository, deleted when the driver ends,
  and returns its path."
  []
  (let [directory (fs/mkdtempSync (path/join (os/tmpdir) "codecloud-many-files-"))
        written-at (js/Date.now)]
    (check/on-finish! #(process/delete! directory))
    (doseq [[relative-path text] (concat @source-files (package-files))]
      (fixtures/write! directory relative-path text))
    (println (str "     wrote " file-count " files in " (js/Math.round (/ (- (js/Date.now) written-at) 1000)) " s"))
    directory))

(defn notice
  "What the analyzer says of the files past the limit, or nil when none."
  []
  (when (pos? (skipped-count))
    (str "Read the first " analyzed-limit " source files and skipped " (skipped-count) " more")))

(defn counted-pages
  "The open totals table's page count for each language, digits alone
  since the view groups thousands, once the counts match expected-pages,
  or nil after `patience` milliseconds."
  [target patience]
  (let [expected (expected-pages)]
    (wait/until #(p/let [counts (p/all (map (fn [label] (dom/pages-of target label)) (keys expected)))
                         digits (map (fn [shown] (string/replace (str shown) #"\D" "")) counts)]
                   (when (= (map str (vals expected)) digits) digits))
                patience 500)))
