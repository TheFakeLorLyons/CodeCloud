(ns codecloud.model.workspace
  "Where clouds live in a workspace. On file systems that ignore case, fold
  it before calling."
  (:require [clojure.string :as string]
            [codecloud.model.source :refer [directory-of file-name]]))

(defn- inside? [directory path]
  (string/starts-with? path (str directory "/")))

(defn nearest-cloud-file
  "Prefers `default-name` within one folder."
  [cloud-file-paths path default-name]
  (->> cloud-file-paths
       (filter #(inside? (directory-of %) path))
       (sort-by (fn [cloud-file-path]
                  [(- (count (directory-of cloud-file-path)))
                   (not= default-name (file-name cloud-file-path))
                   cloud-file-path]))
       first))

(defn ancestor-directories [top path]
  (if-not (inside? top path)
    []
    (loop [directory (directory-of path)
           found []]
      (if (or (= directory top) (not (inside? top directory)))
        (conj found top)
        (recur (directory-of directory) (conj found directory))))))

(defn cloud-home
  "The nearest project folder up to `top`, else `top`."
  [top path project-directory?]
  (or (first (filter project-directory? (ancestor-directories top path))) top))

(defn focus-line
  "The cursor's line when it is on screen, else the middle one."
  [cursor-line first-visible-line last-visible-line]
  (if (<= first-visible-line cursor-line last-visible-line)
    cursor-line
    (quot (+ first-visible-line last-visible-line) 2)))

(defn cloud-name [cloud-file-path default-name]
  (let [cloud-file-name (file-name cloud-file-path)
        folder (file-name (directory-of cloud-file-path))
        stem (string/replace cloud-file-name #"\.cld$" "")]
    (if (or (= cloud-file-name default-name) (string/blank? stem))
      (if (string/blank? folder) "CodeCloud" folder)
      stem)))
