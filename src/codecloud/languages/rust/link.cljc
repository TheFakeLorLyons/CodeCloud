(ns codecloud.languages.rust.link
  "Follows the paths Rust files write to the files that define what they
  name, as the compiler does: through mod declarations, use statements, and
  modules that pass a name on."
  (:require [clojure.string :as string]
            [codecloud.languages.links :as links]
            [codecloud.languages.rust.names :refer [rust-type?]]
            [codecloud.model.source :as source :refer [directory-of]]))

;; A module is [path scope], the scope "" for the file's own and "tests" for a
;; mod tests { ... } in it. A path names {:module module}, {:item [path
;; definition-name]}, with a :member when it goes on to one, or {:outside
;; name} for a crate the cloud lacks. {:within path} is as far as it leads
;; when the text defines no such name, as for what a macro makes. A path into
;; another crate also has that crate's :library file.

(defn- segments [path]
  (cond
    (= "" path) []
    (string/includes? path "::") (string/split path #"::")
    :else [path]))

(defn- joined [parts]
  (string/join "::" parts))

(defn- holds? [folder path]
  (or (string/blank? folder) (string/starts-with? path (str folder "/"))))

(defn- without-extension [path]
  (string/replace path #"\.rs$" ""))

(defn- macro? [own-name]
  (string/ends-with? own-name "!"))

;; Crates

(defn- cargo-package
  "Its name, and the names dependencies go by, as in dice = { package = \"rand\" }."
  [text]
  (let [uncommented (string/replace text #"(?m)^\s*#.*$" "")
        sections (for [section (rest (string/split (str "\n" uncommented) #"\n[ \t]*(?=\[)"))
                       :let [[_ header] (re-find #"^\[+\s*([^\]]+?)\s*\]" section)]
                       :when header]
                   [header section])
        value-of (fn [wanted-header wanted-key]
                   (some (fn [[header section]]
                           (when (= wanted-header header)
                             (second (re-find (re-pattern (str "(?m)^\\s*" wanted-key "\\s*=\\s*[\"']([^\"']+)[\"']")) section))))
                         sections))
        package-name (value-of "package" "name")]
    {:kind :cargo
     :name package-name
     :library-name (value-of "lib" "name")
     :library-path (value-of "lib" "path")
     ;; Without an edition, a package is Rust 2015.
     :first-edition? (and (some? package-name)
                          (not-any? (fn [[header section]] (and (= "package" header) (re-find #"(?m)^\s*edition(?:\.workspace)?\s*=" section)))
                                    sections))
     :renames (into {}
                    (for [[header section] sections
                          :let [[_ own-section] (re-find #"dependencies(?:\.(.+))?$" header)]
                          :when (string/includes? header "dependencies")
                          [_ written renamed] (if own-section
                                                (when-let [[_ renamed] (re-find #"(?m)^\s*package\s*=\s*\"([^\"]+)\"" section)]
                                                  [[nil own-section renamed]])
                                                (re-seq #"(?m)^\s*([\w-]+)\s*=\s*\{[^\n]*\bpackage\s*=\s*\"([^\"]+)\"" section))]
                      [(string/replace written "-" "_") renamed]))}))

(def manifests {"Cargo.toml" cargo-package})

(defn- crate-name
  "Dashes become underscores."
  [package-name]
  (string/replace package-name "-" "_"))

(defn- cargo-packages
  "Deepest folder first."
  [manifests paths]
  (->> manifests
       (filter #(= :cargo (get-in % [:manifest :kind])))
       (map (fn [{:keys [path manifest]}]
              (let [folder (directory-of path)
                    library (source/joined folder (or (:library-path manifest) "src/lib.rs"))]
                (assoc manifest
                       :folder folder
                       :crate (some-> (or (:library-name manifest) (:name manifest)) crate-name)
                       :library (when (contains? paths library) library)))))
       (sort-by (juxt (comp - count :folder) :folder))
       vec))

(defn- package-of
  "With the :renames of a workspace around it."
  [packages path]
  (let [around (filter #(holds? (:folder %) path) packages)]
    (when-let [package (some #(when (:name %) %) around)]
      (assoc package :renames (reduce #(merge (:renames %2) %1) {} around)))))

;; The module tree

(defn- program-order
  "The library first, then the program. A file both declare belongs to the first."
  [path]
  [(case (source/file-name path) "lib.rs" 0 "main.rs" 1 2) path])

(defn- declared-file
  "Looked for beside the declaring file when `beside?`, else in the folder
  named after it."
  [paths path beside? {:keys [scope file] module-name :name}]
  (let [folder (reduce source/joined
                       (if beside? (directory-of path) (without-extension path))
                       (segments scope))
        candidates (if file
                     [(source/joined (if (= "" scope) (directory-of path) folder) file)]
                     [(source/joined folder (str module-name ".rs")) (source/joined folder (str module-name "/mod.rs"))])]
    (some #(when (and (contains? paths %) (not= path %)) %) candidates)))

(defn- with-declared-files
  "Keeps the declarations `tree` already leads somewhere."
  [tree rust-files paths beside?]
  (reduce (fn [found [path {:keys [scope] module-name :name :as declaration}]]
            (let [place [path scope module-name]
                  child (when-not (contains? (:declared tree) place)
                          (declared-file paths path (beside? path) declaration))]
              (if (or (nil? child) (some #{child} (get-in found [:declared place])))
                found
                (-> found
                    (update-in [:declared place] (fnil conj []) child)
                    (update-in [:parents child] #(or % [path scope]))))))
          tree
          (for [{:keys [path rust-paths]} rust-files
                declaration (:declares rust-paths)]
            [path declaration])))

(defn- undeclared-parent
  "By where the file lies, since a macro may declare it, as automod::dir!
  does. nil for a crate of its own."
  [paths {:keys [path definitions]}]
  (let [folder (directory-of path)
        target-folders #{"bin" "tests" "examples" "benches"}
        crate? (or (contains? #{"lib.rs" "main.rs" "mod.rs" "build.rs"} (source/file-name path))
                   (contains? target-folders (source/file-name folder))
                   (some #(= "main" (:name %)) definitions))]
    (when-not crate?
      (some #(when (contains? paths %) %)
            (conj (mapv #(source/joined folder %) ["mod.rs" "lib.rs" "main.rs"]) (str folder ".rs"))))))

(defn- module-tree
  "{:declared {[path scope name] [path ...]} :children {[path scope name]
  path} :parents {path [path scope]}}. A declaration may name one file for
  each platform, and paths go to the first."
  [rust-files paths roots]
  (let [ordered (sort-by (comp program-order :path) rust-files)
        by-name (with-declared-files {:declared {} :parents {}} ordered paths
                  #(or (contains? roots %) (contains? #{"mod.rs" "lib.rs" "main.rs"} (source/file-name %))))
        ;; A file nothing declares, as a test or an example, is a crate of its
        ;; own, with its modules beside it.
        {:keys [declared parents]} (with-declared-files by-name (remove #(contains? (:parents by-name) (:path %)) ordered) paths (constantly true))
        placed (for [{:keys [path] :as facts} ordered
                     :when (not (or (contains? parents path) (contains? roots path)))
                     :let [parent (undeclared-parent paths facts)]
                     :when parent]
                 [path parent])]
    {:declared declared
     :children (into (into {} (for [[path parent] placed] [[parent "" (without-extension (source/file-name path))] path]))
                     (map (fn [[place files]] [place (first files)]))
                     declared)
     :parents (into parents (map (fn [[path parent]] [path [parent ""]])) placed)}))

(defn- root-of [parents path]
  (loop [path path
         steps 0]
    (let [[parent] (get parents path)]
      (if (or (nil? parent) (> steps 100)) path (recur parent (inc steps))))))

;; What each module holds

(defn- owner-and-name
  "[\"tests::Level\" \"draw\"] for tests::Level::draw."
  [definition-name]
  (if-let [joint (string/last-index-of definition-name "::")]
    [(subs definition-name 0 joint) (subs definition-name (+ 2 joint))]
    ["" definition-name]))

(defn- module-contents
  "{[path scope] {:items {name definition-name} :inline #{name} :uses
  {local use} :all [path]}}, :all being what use ...::* brings."
  [{:keys [path definitions rust-paths]}]
  (let [scopes (into #{""} (:inline rust-paths))
        in-scope (fn [contents scope field & update-arguments]
                   (apply update-in contents [[path scope] field] update-arguments))
        with-items (reduce (fn [contents {definition-name :name}]
                             (let [[scope own-name] (owner-and-name definition-name)]
                               (cond-> contents
                                 (contains? scopes scope) (in-scope scope :items #(merge {own-name definition-name} %)))))
                           (into {} (map (fn [scope] [[path scope] {}])) scopes)
                           definitions)
        with-inline (reduce (fn [contents scope]
                              (let [[outer own-name] (owner-and-name scope)]
                                (in-scope contents outer :inline (fnil conj #{}) own-name)))
                            with-items
                            (:inline rust-paths))]
    (reduce (fn [contents {:keys [scope local all?] :as brought}]
              (cond
                all? (in-scope contents scope :all (fnil conj []) (segments (:path brought)))
                local (in-scope contents scope :uses #(merge {local brought} %))
                :else contents))
            with-inline
            ;; A use inside a function comes after the module's.
            (sort-by (comp boolean :inner?) (:uses rust-paths)))))

;; Following a path

(declare path-target)

(defn- held-in
  "What `own-name` means among what the module defines, declares, and uses
  by name. `onward?` when a path goes on from it. `seen` stops names that
  pass one another on."
  [{:keys [contents] :as tree} [path scope :as module] own-name onward? seen]
  (let [{:keys [items inline children uses macros]} (get contents module)
        as-module (if-let [child (get children own-name)]
                    {:module [child ""]}
                    (when (contains? inline own-name) {:module [path (joined (conj (segments scope) own-name))]}))
        as-item (if-let [definition-name (get items own-name)]
                  {:item [path definition-name]}
                  (when-let [defined (get macros own-name)] {:item defined}))
        brought-as (fn [local ending]
                     (when-let [{written :path} (get uses local)]
                       (dissoc (path-target tree module (segments (str written ending)) {:used? true :onward? onward? :seen seen})
                               :library)))]
    (cond
      (and onward? as-module) as-module
      as-item as-item
      :else (let [brought (brought-as own-name nil)]
              ;; With mod parse; and use parse::parse; only what follows the
              ;; name tells which is meant.
              (or (when (:item brought) brought)
                  as-module
                  brought
                  ;; use crate::level also brings the macro level!.
                  (when (macro? own-name) (brought-as (subs own-name 0 (dec (count own-name))) "!")))))))

(defn- passed-on
  "{name module} for all that a use of `module`::* brings."
  [{:keys [contents globs passed]} module]
  (or (get @passed module)
      (let [found (loop [remaining [module]
                         visited #{module}
                         found {}]
                    (if-let [visiting (first remaining)]
                      (let [{:keys [items inline children uses macros]} (get contents visiting)
                            onward (remove visited (get globs visiting))]
                        (recur (into (subvec remaining 1) onward)
                               (into visited onward)
                               (reduce (fn [found own-name] (if (contains? found own-name) found (assoc found own-name visiting)))
                                       found
                                       (concat (keys items) (keys children) (keys uses) (keys macros) inline))))
                      found))]
        (vswap! passed assoc module found)
        found)))

(defn- found-in
  "What the module holds, then what a * brings, then the crate's macros."
  [{:keys [contents globs roots-of memo] :as tree} [path :as module] own-name onward? seen]
  (let [answers (if onward? :onward :last)
        known (-> @memo (get module) (get answers) (get own-name ::unknown))]
    (cond
      (not= ::unknown known) known
      (contains? seen [module own-name onward?]) nil
      :else
      (let [seen (conj seen [module own-name onward?])
            answer (or (held-in tree module own-name onward? seen)
                       (some (fn [brought]
                               (when-let [holder (get (passed-on tree brought) own-name)]
                                 (held-in tree holder own-name onward? seen)))
                             (get globs module))
                       (when-let [defined (when (macro? own-name) (get-in contents [[(get roots-of path) ""] :macros own-name]))]
                         {:item defined}))]
        ;; An answer cut short by `seen` only holds for this question.
        (when (or answer (= 1 (count seen))) (vswap! memo assoc-in [module answers own-name] answer))
        answer))))

(defn- outer-module
  "nil for a crate's root."
  [{:keys [parents]} [path scope]]
  (if (= "" scope)
    (get parents path)
    [path (joined (pop (vec (segments scope))))]))

(defn- crate-named
  "The cloud's library by that name, or nil."
  [{:keys [package-at libraries]} path own-name]
  (let [{:keys [crate library renames]} (get package-at path)
        renamed (get renames own-name)
        wanted (if renamed (crate-name renamed) own-name)]
    (if (= wanted crate) library (get libraries wanted))))

(defn- onward
  "Follows the rest of a path from `found`. `goes-on?` when more follows
  even its last name."
  [tree found remaining goes-on? seen]
  (loop [{:keys [module item] :as found} found
         [own-name & further :as remaining] remaining]
    (cond
      (or (nil? found) (empty? remaining)) found
      module (recur (cond
                      (= "self" own-name) found
                      (= "super" own-name) (some->> (outer-module tree module) (hash-map :module))
                      :else (or (found-in tree module own-name (boolean (or goes-on? (seq further))) seen)
                                {:within (first module)}))
                    further)
      (and item (not (:member found))) (assoc found :member own-name)
      :else found)))

(defn- outside-name
  "As std::fs or serde, for the inspector."
  [[crate module & further]]
  (if (and module (not (rust-type? module)) (or further (contains? #{"std" "core" "alloc"} crate)))
    (str crate "::" module)
    crate))

(defn- path-target
  "nil when only the compiler could tell."
  [{:keys [roots-of package-at] :as tree} [path :as module] [start & further :as parts] {:keys [used? onward? seen] :or {seen #{}}}]
  (let [crate-root [(get roots-of path) ""]
        goes-on? (boolean (or onward? (seq further)))
        follow (fn [found] (onward tree found further (boolean onward?) seen))
        from-module (fn [from] (some-> (found-in tree from start goes-on? seen) follow))
        from-crate (fn [[crate & remaining :as parts]]
                     (if-let [library (crate-named tree path crate)]
                       (some-> (onward tree {:module [library ""]} remaining (boolean onward?) seen) (assoc :library library))
                       {:outside (outside-name parts)}))]
    (case start
      nil nil
      "crate" (follow {:module crate-root})
      "self" (follow {:module module})
      "super" (when-let [outer (outer-module tree module)] (follow {:module outer}))
      "" (when further (from-crate further))
      (or (from-module module)
          ;; Before the 2018 edition, a use statement starts at the crate.
          (when (and used? (not= module crate-root) (:first-edition? (get package-at path)))
            (from-module crate-root))
          (when (and (or used? further) (not (rust-type? start)) (not (macro? start)))
            (from-crate parts))))))

;; Members of types

(defn- members-by-type
  "{[path type] {member [path definition-name]}}, wherever the impl is."
  [tree rust-files]
  (reduce (fn [members {:keys [path definitions rust-paths]}]
            (let [by-owner (group-by (comp first owner-and-name :name) definitions)]
              (reduce (fn [members {:keys [scope] written :path}]
                        (let [owner (joined (conj (segments scope) (peek (segments written))))
                              {:keys [item]} (path-target tree [path scope] (segments written) {})]
                          (cond-> members
                            item (update item #(merge (into {}
                                                            (map (fn [{definition-name :name}]
                                                                   [(second (owner-and-name definition-name)) [path definition-name]]))
                                                            (get by-owner owner))
                                                      %)))))
                      members
                      (:owners rust-paths))))
          {}
          rust-files))

(defn- alias-target
  "The type that type Name = Other; stands for, or nil outside the cloud."
  [tree path {:keys [scope] written :path}]
  (let [{:keys [item member]} (path-target tree [path scope] (segments written) {})]
    (when-not member item)))

(defn- with-aliased
  "Holds a type's members under its other names too."
  [members tree rust-files]
  (let [stands-for (into {}
                         (for [{:keys [path rust-paths]} rust-files
                               {alias-name :name :as aliased} (:aliases rust-paths)
                               :let [item (alias-target tree path aliased)]
                               :when item]
                           [[path alias-name] item]))
        ;; An alias may stand for another, or in broken code for itself.
        most-steps 10]
    (reduce (fn [members [alias-item item]]
              (let [aliased (nth (iterate #(get stands-for % %) item) most-steps)]
                (cond-> members
                  (get members aliased) (update alias-item #(merge (get members aliased) %)))))
            members
            stands-for)))

(defn- local-key
  "Parts joined by dots, as the view looks them up."
  [written]
  (if (string/includes? written "::")
    (string/replace written #"::(?=.)" "::.")
    written))

(defn- binds-of
  "A type also leads to its members. A module is written with its ::."
  [written {[_path scope] :module [_defining definition-name] :item}]
  (let [bind (fn [written definition-name] {:local (local-key written) :name definition-name :passed-on? true})]
    (cond
      (nil? definition-name) [(bind (str written "::") (when-not (= "" scope) (str scope "::")))]
      (rust-type? (peek (segments written))) [(bind written definition-name) (bind (str written "::") (str definition-name "::"))]
      :else [(bind written definition-name)])))

(defn- module-binds
  "As crate::level:: in crate::level::Level, when that page defines what it names."
  [tree module parts {:keys [item] own-module :module}]
  (let [through (when (next parts) (path-target tree module (pop parts) {:used? true :onward? true}))]
    (cond
      ;; Only the :: after a module tells it from a local, and a path of
      ;; several parts is never a local.
      own-module (when (next parts) [{:local (local-key (joined parts)) :name nil :passed-on? true}])
      (and item (= (first item) (first (:module through)))) (binds-of (joined (pop parts)) through))))

(defn- with-outside [gathered outside-name line written]
  (links/with-outside gathered outside-name line
                      (when written (map :local (concat (binds-of written {:item [nil written]}) (binds-of written {}))))))

(defn- with-library
  "A path into another crate depends on that crate's library too, whichever
  file defines the name."
  [gathered path {:keys [library]} parts line]
  (let [crate (first (remove #{""} parts))]
    (if (and library (not= path library))
      (links/with-line gathered library {:written crate :line line :binds (binds-of crate {:module [library ""]})})
      gathered)))

(defn- with-declared [gathered {:keys [declared]} {:keys [path rust-paths]}]
  (reduce (fn [gathered [child {:keys [line] module-name :name}]]
            (links/with-line gathered child {:written module-name :line line :binds (binds-of module-name {:module [child ""]})}))
          gathered
          (for [{:keys [scope] module-name :name :as declaration} (:declares rust-paths)
                child (get declared [path scope module-name])]
            [child declaration])))

(defn- with-brought
  "The whole file's use statements first, so a test's own don't hide them."
  [gathered tree {:keys [path rust-paths]}]
  (reduce (fn [gathered {:keys [scope local all? line] written :path}]
            (let [target-of #(path-target tree [path scope] (segments %) {:used? true})
                  named (target-of written)
                  called (when (and local (or (nil? named) (:within named))) (target-of (str written "!")))
                  found (if (:item called) called named)
                  [written local] (if (some-> found :item second macro?) [(str written "!") (str local "!")] [written local])
                  reached (or (first (:item found)) (first (:module found)) (:within found))
                  gathered (with-library gathered path found (segments written) line)]
              (cond
                (:outside found) (with-outside gathered (:outside found) line local)
                (and reached (not= path reached))
                (links/with-line gathered reached {:written written :line line :all? (and all? (some? (:module found)))
                                             :binds (when-not (or all? (:within found))
                                                      (concat (when local (binds-of local found))
                                                              (binds-of written found)
                                                              (module-binds tree [path scope] (segments written) found)))})
                :else gathered)))
          gathered
          (sort-by (juxt (comp boolean :inner?) (comp count :scope)) (:uses rust-paths))))

(defn- with-aliases
  "From any page that comes by this one."
  [gathered tree {:keys [path rust-paths]}]
  (reduce (fn [gathered {alias-name :name written :path :keys [line] :as aliased}]
            (let [[reached definition-name] (alias-target tree path aliased)]
              (if (or (nil? reached) (= path reached))
                gathered
                (links/with-line gathered reached {:written written :line line
                                             :binds [{:local (str (second (owner-and-name alias-name)) "::") :name (str definition-name "::")
                                                      :passed-on? true}]}))))
          gathered
          (:aliases rust-paths)))

(defn- written-binds [tree module parts {:keys [item member] :as found}]
  (when (and (or (:module found) item) (next parts))
    (let [named (cond-> parts member pop)
          {through :module} (when (and item (next named)) (path-target tree module (pop named) {}))]
      (if (and through (= (first through) (first item)))
        (binds-of (joined (pop named)) {:module through})
        (binds-of (joined named) found)))))

(defn- with-written
  "Counts both a type and its member."
  [gathered tree members {:keys [path rust-paths]}]
  (let [module-of (into {} (map (fn [scope] [scope [path scope]])) (distinct (map first (:written rust-paths))))]
    (reduce (fn [gathered [scope written use-count line implied]]
              (let [parts (segments written)
                    module (get module-of scope)
                    {:keys [item member outside within] named :module :as found} (path-target tree module parts {})
                    own-member (when member (get (get members item) member))
                    binds (delay (written-binds tree module parts found))
                    gathered (with-library gathered path found parts line)
                    with-uses (fn [gathered [defining definition-name] use-count]
                                (cond
                                  (zero? use-count) gathered
                                  (= path defining) (update-in gathered [:own definition-name] (fnil + 0) use-count)
                                  :else (links/with-line gathered defining
                                          {:written written :line line :uses {definition-name use-count}
                                           :binds (when (= defining (first item)) @binds)})))]
                (cond
                  outside (with-outside gathered outside line (first (remove #{""} parts)))
                  (and within (not= path within)) (links/with-line gathered within {:written written :line line})
                  (and named (next parts) (not= path (first named)))
                  (links/with-line gathered (first named) {:written written :line line :binds @binds})
                  :else (cond-> gathered
                          item (with-uses item (- use-count implied))
                          own-member (with-uses own-member use-count)))))
            gathered
            (:written rust-paths))))

(defn- paths-followed [{:keys [tree members]} facts]
  (-> links/nothing-found
      (with-declared tree facts)
      (with-brought tree facts)
      (with-aliases tree facts)
      (with-written tree members facts)))

(defn- with-globs
  "A path to a * may start at a name another * brings, so this repeats
  until nothing new turns up."
  [{:keys [contents] :as tree}]
  (let [starred (filter (comp :all val) contents)
        most-rounds 6]
    (loop [globs {}
           round 1]
      (let [tree (assoc tree :globs globs :passed (volatile! {}) :memo (volatile! {}))
            found (into {}
                        (map (fn [[module {:keys [all]}]]
                               [module (into []
                                             (comp (keep #(:module (path-target tree module % {:used? true :onward? true})))
                                                   (remove #{module})
                                                   (distinct))
                                             all)]))
                        starred)]
        (if (or (= found globs) (= round most-rounds))
          tree
          (recur found (inc round)))))))

(defn- with-macros
  "A crate's macros need no use statement within it. Test files can share
  one file, each a crate of its own."
  [contents rust-files parents children]
  (let [children-of (reduce (fn [found [[path] child]] (update found path (fnil conj []) child)) {} children)
        macros-of (into {} (for [{:keys [path definitions]} rust-files]
                             [path (for [{:keys [kind] definition-name :name} definitions :when (= :macro kind)]
                                     [(second (owner-and-name definition-name)) [path definition-name]])]))
        files-of (fn [root]
                   (loop [remaining [root]
                          visited #{root}]
                     (if-let [path (peek remaining)]
                       (let [further (remove visited (get children-of path))]
                         (recur (into (pop remaining) further) (into visited further)))
                       (sort-by program-order visited))))]
    (reduce (fn [contents root]
              (let [macros (into {} (mapcat macros-of) (files-of root))]
                (cond-> contents (seq macros) (assoc-in [[root ""] :macros] macros))))
            contents
            (remove #(contains? parents %) (map :path rust-files)))))

(defn- crate-tree [rust-files manifests]
  (let [paths (into #{} (map :path) rust-files)
        packages (cargo-packages manifests paths)
        {:keys [declared parents children]} (module-tree rust-files paths (into #{} (keep :library) packages))
        contents (reduce (fn [contents [[path scope own-name] child]]
                           (assoc-in contents [[path scope] :children own-name] child))
                         (into {} (map module-contents) rust-files)
                         children)]
    (with-globs {:declared declared
                 :parents parents
                 :package-at (into {} (map (juxt identity #(package-of packages %))) paths)
                 :libraries (into {} (keep (fn [{:keys [crate library]}] (when library [crate library]))) (rseq packages))
                 :roots-of (into {} (map (juxt identity #(root-of parents %))) paths)
                 :contents (with-macros contents rust-files parents children)})))

(defn- seen-by-others
  "What other files' paths can depend on. Editing inside a function leaves
  it alone."
  [{:keys [path definitions rust-paths]}]
  (let [without-line #(dissoc % :line)]
    [path
     (mapv (juxt :kind :name) definitions)
     (mapv without-line (:declares rust-paths))
     (mapv without-line (:uses rust-paths))
     (:inline rust-paths)
     (:owners rust-paths)
     (mapv without-line (:aliases rust-paths))]))

(defn- modules-and-members [rust-files manifests _settings]
  (let [tree (crate-tree rust-files manifests)]
    {:tree tree :members (with-aliased (members-by-type tree rust-files) tree rust-files)}))

(def with-modules
  "Adds what each file imports."
  (links/following {:written-fact :rust-paths
                    :seen-by-others seen-by-others
                    :project modules-and-members
                    :gather paths-followed}))
