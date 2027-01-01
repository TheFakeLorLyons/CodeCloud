(ns codecloud.languages.c.link
  "Pairs C and C++ headers with their sources."
  (:require [clojure.set :as set]
            [clojure.string :as string]
            [codecloud.model.source :as source]))

(def ^:private source-extensions #{"c" "cc" "cpp" "cxx" "c++"})
(def ^:private header-extensions #{"h" "hh" "hpp" "hxx" "h++"})
(def ^:private module-extensions #{"cppm" "ixx" "mpp" "cxxm" "ccm" "c++m"})

(def ^:private program-starts #{"main" "wmain" "WinMain"})

(defn- stem [path]
  (let [file-name (source/file-name path)
        dot-index (string/last-index-of file-name ".")]
    (if (and dot-index (pos? dot-index)) (subs file-name 0 dot-index) file-name)))

(defn- file-role
  ":source, :header, :interface, or :inline, by extension."
  [path]
  (let [extension (source/file-extension path)]
    (cond
      (contains? source-extensions extension) :source
      (contains? header-extensions extension) :header
      (contains? module-extensions extension) :interface
      :else :inline)))

(defn- unit-role
  "A module unit is an :interface when it exports its module, else an
  :implementation."
  [{:keys [path module]}]
  (cond
    (nil? module) (file-role path)
    (:export? module) :interface
    :else :implementation))

(defn- in-folder-of [paths path]
  (filter #(= (source/directory-of %) (source/directory-of path)) paths))

(def ^:private layout-folders
  "Folders that part headers from sources and say nothing of the project."
  #{"include" "includes" "inc" "headers" "src" "source" "sources" "lib" "public" "private"})

(defn- place-of
  "Its :folders, and the :names among them that say which project it is in."
  [path]
  (let [folders (string/split (source/directory-of path) #"/")]
    {:folders folders
     :names (into #{} (comp (map string/lower-case) (remove string/blank?) (remove layout-folders)) folders)}))

(defn- of-one-project?
  "As core/src and core/include/opencv2/core are."
  [{:keys [names]} {other-names :names}]
  (or (set/subset? names other-names) (set/subset? other-names names)))

(defn- shared-start [left right]
  (count (take-while true? (map = left right))))

(defn- nearness
  "Folders shared from the root, then from the files up, as include/net and
  src/net share net."
  [{:keys [folders]} {other-folders :folders}]
  [(shared-start folders other-folders) (shared-start (rseq folders) (rseq other-folders))])

(defn- nearest
  "nil when none is, or several are as near."
  [place-at path paths]
  (let [place (place-at path)
        by-nearness (group-by #(nearness place (place-at %)) (filter #(of-one-project? place (place-at %)) paths))
        [_ found] (last (sort-by key by-nearness))]
    (when (= 1 (count found))
      (first found))))

(defn- apart-pairs
  "{header source} across folders: the only two there are, else each the
  other's nearest."
  [headers sources]
  (if (= 1 (count headers) (count sources))
    {(first headers) (first sources)}
    (let [place-at (into {} (map (juxt identity place-of)) (concat headers sources))]
      (into {}
            (keep (fn [header]
                    (when-let [found (nearest place-at header sources)]
                      (when (= header (nearest place-at found headers))
                        [header found]))))
            headers))))

(defn- stem-pairs
  "{header source} for files of one stem. The lone source in the header's
  folder comes first."
  [paths]
  (let [{sources :source headers :header inlines :inline} (group-by file-role paths)
        beside-source (into {}
                            (keep (fn [companion]
                                    (let [beside (in-folder-of sources companion)]
                                      (when (= 1 (count beside)) [companion (first beside)]))))
                            (concat headers inlines))
        lone-sources (remove (set (vals beside-source)) sources)
        lone-headers (remove #(contains? beside-source %) headers)
        paired (into beside-source (apart-pairs lone-headers lone-sources))]
    (into paired
          (keep (fn [inline]
                  (let [beside (in-folder-of headers inline)]
                    (when (and (not (contains? paired inline)) (= 1 (count beside)))
                      [inline (get paired (first beside) (first beside))]))))
          inlines)))

(defn- program?
  "It has a main and implements no header, as Lua's lua.c beside lua.h."
  [{:keys [definitions]}]
  (boolean (some #(contains? program-starts (:name %)) definitions)))

(defn- module-pairs
  "{interface implementation}, when it is the only one, or the only one of
  that stem."
  [file-facts]
  (into {}
        (keep (fn [units]
                (let [{interfaces true implementations false} (group-by (comp true? :export? :module) units)
                      interface-path (:path (first interfaces))
                      candidates (if (= 1 (count implementations))
                                   implementations
                                   (filter #(= (stem interface-path) (stem (:path %))) implementations))]
                  (when (and (= 1 (count interfaces)) (= 1 (count candidates)))
                    [interface-path (:path (first candidates))]))))
        (vals (group-by (comp :name :module)
                        (filter #(and (:module %) (nil? (get-in % [:module :partition]))) file-facts)))))

(defn with-companions
  "Adds :file-role, and to each header its :companion, the source its page
  sits beside."
  [file-facts _manifests _settings]
  (let [paths (keep (fn [facts] (when-not (or (:module facts) (program? facts)) (:path facts))) file-facts)
        companion-of (into (module-pairs file-facts) (mapcat stem-pairs) (vals (group-by stem paths)))]
    (mapv (fn [{:keys [path] :as facts}]
            (cond-> (assoc facts :file-role (unit-role facts))
              (contains? companion-of path) (assoc :companion (get companion-of path))))
          file-facts)))
