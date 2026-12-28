(ns codecloud.languages.java.link
  "Finds the types and members that Java files name, as the compiler does:
  among the types around a name, the imports, the file's package, and what a
  type inherits."
  (:require [clojure.string :as string]
            [codecloud.languages.java.names :refer [java-parts type-name?]]
            [codecloud.languages.links :as links]
            [codecloud.model.source :as source]))

;; A type is [path type-name], as ["src/a/Level.java" "Level.Cell"], and so is
;; a member, as ["src/a/Level.java" "Level.draw"].

(defn- outer-and-own
  "[\"Level.Cell\" \"at\"] for Level.Cell.at."
  [written]
  (if-let [dot-index (string/last-index-of written ".")]
    [(subs written 0 dot-index) (subs written (inc dot-index))]
    ["" written]))

(defn- within [outer own-name]
  (if (= "" outer) own-name (str outer "." own-name)))

(defn- outward
  "\"Level.Cell\", \"Level\", and \"\"."
  [scope]
  (take-while some? (iterate #(when-not (= "" %) (first (outer-and-own %))) scope)))

(defn- package-of
  "Files that declare none share only with those in their folder."
  [{:keys [path java-names]}]
  (or (:package java-names) (str "/" (source/directory-of path))))

(defn- shared-folders [path other-path]
  (count (take-while true? (map = (string/split path #"/") (string/split other-path #"/")))))

(defn- nearest
  "The type in the file nearest to `path`, since projects in one cloud may
  each have a class of that name."
  [path types]
  (if (next types)
    (first (sort-by (fn [[other-path]] [(- (shared-folders path other-path)) other-path]) types))
    (first types)))

;; What all files say together

(defn- types-and-members
  "{:types {qualified-name [type]} :members {type {own-name member}} :files
  {path java-names} :packages #{name}}. :inherited fills in as types are asked
  about."
  [java-files _manifests]
  (reduce (fn [project {:keys [path definitions java-names] :as facts}]
            (let [package (package-of facts)]
              (reduce (fn [project {:keys [kind] defined :name}]
                        (let [[outer own-name] (outer-and-own defined)]
                          (cond-> project
                            (= :type kind) (-> (update-in [:types (str package "." defined)] (fnil conj []) [path defined])
                                               (update-in [:members [path defined]] #(or % {})))
                            (not= "" outer) (update-in [:members [path outer]] #(merge {own-name [path defined]} %)))))
                      (-> project
                          (assoc-in [:files path] (assoc java-names :package package))
                          (update :packages conj package))
                      definitions)))
          {:types {} :members {} :files {} :packages #{} :inherited (volatile! {})}
          java-files))

;; Following a name

(declare member-of)

(defn- imported-types
  "Those an import brings by that name."
  [{:keys [types files]} path own-name]
  (let [{:keys [imports]} (get files path)]
    (or (some (fn [{:keys [all?] imported :path}]
                (when (and (not all?) (= own-name (second (outer-and-own imported)))) (or (get types imported) [])))
              imports)
        (get types (str (:package (get files path)) "." own-name))
        (some (fn [{:keys [all?] imported :path}] (when all? (get types (str imported "." own-name)))) imports))))

(defn- type-named
  "[types remaining] for the longest start of `names` that names a type,
  after the types it is nested in."
  [{:keys [types members] :as project} path scope [own-name & more :as names]]
  (let [around (some (fn [outer]
                       (let [candidate [path (within outer own-name)]]
                         (cond
                           (contains? members candidate) candidate
                           ;; A type nested in one that this type extends.
                           (contains? members [path outer]) (let [inherited (member-of project [path outer] own-name)]
                                                              (when (contains? members inherited) inherited)))))
                     (outward scope))
        found (or around (nearest path (imported-types project path own-name)))]
    (if found
      (loop [found [found]
             more more]
        (let [[found-path type-name] (peek found)
              nested [found-path (within type-name (first more))]]
          (if (and (seq more) (contains? members nested)) (recur (conj found nested) (rest more)) [found more])))
      (when-not (type-name? own-name)
        (let [[package named] (split-with (complement type-name?) names)
              [qualified-path type-name :as qualified] (nearest path (get types (string/join "." (concat package (take 1 named)))))]
          (when qualified
            (type-named project qualified-path type-name named)))))))

(defn- type-written
  "The type that all of `written` names, or nil."
  [project path scope written]
  (let [[found remaining] (type-named project path scope (java-parts written))]
    (when (empty? remaining) (peek found))))

(defn- supers-of [{:keys [files] :as project} [path type-name]]
  (keep #(type-written project path (first (outer-and-own type-name)) %)
        (get-in files [path :supers type-name])))

(defn- member-of
  "Its own or the nearest inherited one."
  ([project type own-name] (member-of project type own-name #{}))
  ([{:keys [members inherited] :as project} type own-name seen]
   (or (get-in members [type own-name])
       (when-not (or (= "new" own-name) (contains? seen type))
         (when-not (contains? @inherited type)
           ;; Finding them may ask about this type again.
           (vswap! inherited assoc type [])
           (vswap! inherited assoc type (vec (supers-of project type))))
         (some #(member-of project % own-name (conj seen type)) (get @inherited type))))))

(defn- type-given
  "What a field holds or a method returns."
  [{:keys [files] :as project} [path defined] called?]
  (let [[outer own-name] (outer-and-own defined)]
    (some->> (get-in files [path :gives outer (cond-> own-name called? (str "()"))])
             (type-written project path outer))))

(defn- member-around
  "For a bare name: a member of the types around it, or one that a static
  import brings."
  [{:keys [files] :as project} path scope own-name]
  (or (some #(member-of project [path %] own-name) (remove #{""} (outward scope)))
      (some (fn [{:keys [static? all?] imported :path}]
              (let [[outer imported-name] (if all? [imported own-name] (outer-and-own imported))]
                (when (and static? (= own-name imported-name))
                  (some-> (type-written project path "" outer) (as-> type (member-of project type own-name))))))
            (get-in files [path :imports]))))

(defn- without-call [written]
  (string/replace written "()" ""))

(defn- type-after
  "What a chain goes on from after `member`, or nil at its end."
  [project member written more]
  (when (and member more)
    (type-given project member (not= written (without-call written)))))

(defn- members-along
  "Each member that `names` reach from `type`, through what fields hold and
  methods return. nil for a constructor the type leaves out."
  [project type names]
  (loop [type type
         [written & more] names
         found []]
    (let [member (when (and type written) (member-of project type (without-call written)))]
      (cond
        (and type (= "new()" written)) (recur type more (conj found member))
        member (recur (type-after project member written more) more (conj found member))
        :else found))))

(defn- named-by-import? [{:keys [files]} path own-name]
  (some (fn [{:keys [static? all?] imported :path}] (and (not (or static? all?)) (= own-name (second (outer-and-own imported)))))
        (get-in files [path :imports])))

(defn- followed
  "{:types :members :names-in-type}, what a path leads to."
  [project path scope [start & more :as names]]
  (let [members-from (fn [member written further]
                       (when member (into [member] (members-along project (type-after project member written further) further))))]
    (if (= "super" start)
      {:names-in-type 1
       :members (members-from (some #(member-of project % (without-call (first more))) (supers-of project [path scope])) (first more) (next more))}
      (let [[types remaining] (type-named project path scope names)]
        (cond
          types {:types types :names-in-type (- (count names) (count remaining)) :members (members-along project (peek types) remaining)}
          ;; Its file is outside the cloud.
          (named-by-import? project path start) {:names-in-type 0}
          :else {:names-in-type 0 :members (members-from (member-around project path scope (without-call start)) start more)})))))

;; What a file's names lead to

(defn- bind
  [written [_path defined]]
  {:local written :name defined :passed-on? true})

(defn- outside-package
  "As java.util for java.util.Map.Entry."
  [imported]
  (or (not-empty (string/join "." (take-while (complement type-name?) (java-parts imported)))) imported))

(defn- with-imported [gathered project {:keys [path java-names]}]
  (reduce (fn [gathered {:keys [static? all? line] imported :path}]
            (let [type-path (if (and static? (not all?)) (first (outer-and-own imported)) imported)
                  type (type-written project path "" type-path)]
              (cond
                (= path (first type)) gathered
                type (links/with-line gathered (first type)
                       {:written imported :line line
                        :binds (cond-> [(bind type-path type)]
                                 (not (or static? all?)) (conj (bind (second (outer-and-own type-path)) type)))})
                (and all? (contains? (:packages project) imported)) gathered
                :else (links/with-outside gathered (outside-package imported) line
                        (when-not all? [imported (second (outer-and-own imported))])))))
          gathered
          (:imports java-names)))

(defn- member-written
  "How the view reads the last of `names`, as Level.draw for a bare draw."
  [scope names]
  (without-call (if (next names) (string/join "." names) (within scope (peek names)))))

(defn- member-of-field
  "How the view reads width in maze.width, as Maze.width, given the field and
  the names from it on."
  [{:keys [files]} path [field-path defined] [field-name own-name]]
  (let [[outer] (outer-and-own (str defined))]
    (when (and (= path field-path) own-name)
      (some-> (get-in files [path :gives outer field-name]) (str "." (without-call own-name))))))

(defn- with-written
  "Counts each type and member a path leads to but the `implied` names it
  starts with. The view reads no further into a path than its first member,
  or that of a field, so only that far are names bound."
  [gathered project {:keys [path java-names]}]
  (reduce (fn [gathered [scope written use-count line implied]]
            (let [names (java-parts written)
                  {:keys [types members names-in-type]} (followed project path scope names)
                  names-to #(subvec names 0 %)
                  outermost (- names-in-type (dec (count types)))
                  type-names (map #(string/join "." (names-to %)) (range outermost (inc names-in-type)))
                  member-names (when (seq members)
                                 [(member-written scope (names-to (inc names-in-type)))
                                  (when (zero? names-in-type) (member-of-field project path (first members) names))])]
              (reduce (fn [gathered [found local length]]
                        (if (or (nil? found) (<= length implied))
                          gathered
                          (links/with-use gathered path found use-count
                            {:written written :line line :binds (when local [(bind local found)])})))
                      gathered
                      (concat (map vector types type-names (iterate inc outermost))
                              (map vector members (concat member-names (repeat nil)) (iterate inc (inc names-in-type)))))))
          gathered
          (:written java-names)))

(defn- names-followed [project facts]
  (-> links/nothing-found
      (with-imported project facts)
      (with-written project facts)))

(defn- seen-by-others
  "What other files' names can depend on. Editing inside a method leaves it
  alone."
  [{:keys [path definitions java-names]}]
  [path
   (mapv (juxt :kind :name) definitions)
   (mapv #(dissoc % :line) (:imports java-names))
   (dissoc java-names :imports :written)])

(def with-types
  "Adds what each file imports."
  (links/following {:written-fact :java-names
                    :seen-by-others seen-by-others
                    :project types-and-members
                    :gather names-followed}))
