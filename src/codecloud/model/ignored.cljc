(ns codecloud.model.ignored
  "What a cloud leaves out and the viewer may still show. Folder paths end
  in a slash."
  (:require [clojure.string :as string]
            [codecloud.model.source :as source]))

(def ^:private binary-extensions
  #{"7z" "a" "avif" "bin" "bmp" "bz2" "class" "db" "dll" "dmg" "dylib" "eot" "exe" "flac" "gif" "gz" "icns" "ico"
    "iso" "jar" "jpeg" "jpg" "lib" "m4a" "mov" "mp3" "mp4" "o" "obj" "ogg" "otf" "pdf" "png" "psd" "pyc" "rar"
    "so" "sqlite" "tgz" "tif" "tiff" "ttf" "vsix" "war" "wasm" "wav" "webm" "webp" "woff" "woff2" "xz" "zip"})

(defn folder-path? [path]
  (string/ends-with? path "/"))

(defn readable? [path]
  (not (contains? binary-extensions (source/file-extension path))))

(defn valid-path?
  "Relative, inside the cloud's folder. \"\" is the folder itself."
  [path]
  (and (string? path)
       (or (= "" path)
           (let [segments (string/split (if (folder-path? path) (subs path 0 (dec (count path))) path) #"/" -1)]
             (and (not (string/starts-with? path "/"))
                  (not (string/includes? path "\\"))
                  (every? #(not (contains? #{"" "." ".."} %)) segments))))))

(defn chosen-paths [value]
  (if (sequential? value)
    (filterv #(and (valid-path? %) (not= "" %)) value)
    []))

(defn shown-predicate [shown-paths]
  (let [folders (filterv folder-path? shown-paths)
        files (set (remove folder-path? shown-paths))]
    (fn [path]
      (boolean (or (contains? files path)
                   (some #(string/starts-with? path %) folders))))))

(defn shown-by
  ":folder when a folder holding `path` was chosen, :itself when it was, else nil."
  [shown-paths path]
  (cond
    (some #(and (folder-path? %) (not= % path) (string/starts-with? path %)) shown-paths) :folder
    (some #{path} shown-paths) :itself))

(defn toggled [shown-paths path]
  (if (some #{path} shown-paths)
    (filterv #(not= path %) shown-paths)
    (conj (vec shown-paths) path)))

(defn- outermost-folder [folder-ignored? path]
  (let [segments (string/split path #"/")]
    (some (fn [depth]
            (let [folder (string/join "/" (take depth segments))]
              (when (folder-ignored? folder) (str folder "/"))))
          (range 1 (count segments)))))

(defn- inside-any? [folders path]
  (some #(and (not= % path) (string/starts-with? path %)) folders))

(defn- sorted-entries [entries]
  (vec (sort-by (juxt (comp not :folder?) :path) entries)))

(defn entries
  "[{:path :folder? :reason}], folders first. The reason is :git, :cloud, or :type."
  [{:keys [git-ignored files cloud-ignored? cloud-folder-ignored? read?]}]
  (let [git-entries (keep (fn [path]
                            (cond
                              (folder-path? path) {:path path :folder? true :reason :git}
                              (readable? path) {:path path :folder? false :reason :git}))
                          git-ignored)
        file-entries (keep (fn [path]
                             (cond
                               (cloud-ignored? path) (if-let [folder (outermost-folder cloud-folder-ignored? path)]
                                                       {:path folder :folder? true :reason :cloud}
                                                       (when (readable? path) {:path path :folder? false :reason :cloud}))
                               (and (not (read? path)) (readable? path)) {:path path :folder? false :reason :type}))
                           files)
        unique (vals (reduce (fn [by-path {:keys [path] :as entry}]
                               (if (contains? by-path path) by-path (assoc by-path path entry)))
                             {}
                             (concat git-entries file-entries)))
        listed-folders (filterv folder-path? (map :path unique))]
    (sorted-entries (remove (fn [{:keys [path]}]
                              (or (= ".git/" path)
                                  (string/starts-with? path ".git/")
                                  (inside-any? listed-folders path)))
                            unique))))

(defn child-entries [folder children]
  (sorted-entries (keep (fn [{child-name :name :keys [folder?]}]
                          (cond
                            (= ".git" child-name) nil
                            folder? {:path (str folder child-name "/") :folder? true}
                            (readable? child-name) {:path (str folder child-name) :folder? false}))
                        children)))

(defn limited [listed most]
  {:entries (vec (take most listed))
   :more (max 0 (- (count listed) most))})
