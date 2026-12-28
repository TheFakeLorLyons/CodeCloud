(ns codecloud.model.uncommitted
  "What changed since the last commit, as the cards of a tour. Their
  changes are in the files already, so accepting one keeps it, and
  rejecting it puts the old code back.

  A change made in many places, as a new name is, has one card. The others
  have one for each definition that changed, or for each file or folder
  when that would be too many to walk through."
  (:require [clojure.string :as string]
            [codecloud.counting :refer [counted some-of]]
            [codecloud.model.change :as change]
            [codecloud.model.excerpt :as excerpt]
            [codecloud.model.line-changes :as line-changes]
            [codecloud.model.source :as source]
            [codecloud.model.tour :as tour]
            [codecloud.model.tour-writing :as tour-writing]))

(def tour-path
  "The file of the tour, written anew each time it is asked for."
  "tours/uncommitted.tour.edn")

(defn changed-files
  "[{:path :base-text :definitions}] of a snapshot of the working tree,
  those of the most important pages first, then {:path :gone?} of files
  that aren't there any more. Only the files and folders at `paths`, when
  given. No tours, nor what was picked on them."
  [{:keys [namespaces gone-files]} & [paths]]
  (filter (fn [{:keys [path]}]
            (not (or (tour/tour-path? path)
                     (tour/answers-path? path)
                     (and paths (not-any? #(source/inside? path %) paths)))))
          (concat (for [{:keys [files definitions]} (->> (vals namespaces)
                                                         (filter #(some :base-text (:files %)))
                                                         (sort-by (juxt (comp - :importance) :id)))
                        {:keys [path base-text]} files
                        :when base-text]
                    {:path path :base-text base-text :definitions (excerpt/definitions-of definitions path)})
                  (for [path gone-files]
                    {:path path :gone? true}))))

;; What a change is

(defn- without-shared-namespace
  "So a definition's new name is the same change where others use it."
  [[from to]]
  (let [[[_ from-namespace from-name] [_ to-namespace to-name]] (map #(re-matches #"(.+)/(.+)" %) [from to])]
    (if (and from-name (= from-namespace to-namespace))
      {:from from-name :to to-name}
      {:from from :to to})))

(defn- same-change
  "What tells a change made in several places: {:from :to}, words that
  others took the place of, or whole lines, or :layout for lines that only
  differ in their spacing."
  [old-lines new-lines]
  (let [[old-marks new-marks] (map #(mapcat source/words-and-marks %) [old-lines new-lines])
        word? #(re-find #"[A-Za-z_]|[^\u0000-\u007F]" (str %))
        [{:keys [from to] :as replaced} & more] (when (= (count old-marks) (count new-marks))
                                                  (sequence (comp (remove (partial apply =)) (map without-shared-namespace) (distinct))
                                                            (map vector old-marks new-marks)))
        whole #(string/join "\n" (map string/trim %))]
    (cond
      (= old-marks new-marks) :layout
      (and (word? from) (word? to) (empty? more)) replaced
      (some word? (concat old-marks new-marks)) {:from (whole old-lines) :to (whole new-lines)})))

(defn- reaches?
  "Whether some of a stretch's new lines are among `first-line` to
  `last-line`, or the place between them where lines were removed."
  [{[from to] :new} [first-line last-line]]
  (and (<= first-line to) (< from last-line)))

(defn- names-around
  "Of the definition that holds the stretch, or else of those it reaches
  into."
  [definitions {[from to] :new :as stretch}]
  (let [reached (filter (fn [{:keys [line end-line]}] (and line (reaches? stretch [line (or end-line line)]))) definitions)
        holding (filter (fn [{:keys [line end-line]}] (and (<= line (inc from)) (<= to (or end-line line)))) reached)]
    (into [] (comp (map :name) (distinct)) (if (seq holding) [(apply max-key :line holding)] reached))))

(defn- with-lines [{:keys [base-text text] :as file}]
  (let [text (source/normalize-text text)]
    (assoc file :text text :old-lines (source/split-lines base-text) :new-lines (source/split-lines text))))

(defn- stretches
  "[{:path :old :new :names :removed-line :same}], :old and :new being the
  lines of each as indexes, [from to] with `to` after the last. One removed
  between definitions, as a whole one is, has its first line as
  :removed-line."
  [{:keys [path old-lines new-lines definitions]}]
  (for [{[old-from old-to] :old [new-from new-to] :new :as hunk} (line-changes/hunks old-lines new-lines)
        :let [removed (subvec old-lines old-from old-to)
              names (names-around definitions hunk)]]
    (assoc hunk
           :path path
           :names names
           :removed-line (when (and (seq new-lines) (empty? names) (= new-from new-to))
                           (some #(when-not (string/blank? %) (string/trim %)) removed))
           :same (same-change removed (subvec new-lines new-from new-to)))))

(defn- in-many-places
  "What is the same in several of the places that `place-of` tells."
  [place-of stretches]
  (into #{}
        (comp (filter (fn [[same found]] (and same (next (distinct (map place-of found)))))) (map key))
        (group-by :same stretches)))

;; Quoting it

(defn- quoted
  "A stretch as a change, with as few lines around it as tell its place,
  reaching at most halfway to the stretches `above` and `below`. nil when
  none do."
  [{:keys [path old-lines new-lines base-text text]} {[old-from old-to] :old [new-from new-to] :new} above below]
  (let [most-lines-around 12
        room-above (if above (quot (- new-from (second (:new above))) 2) new-from)
        room-below (if below (quot (- (first (:new below)) new-to) 2) (- (count new-lines) new-to))
        words (fn [lines from to] (string/join "\n" (subvec lines from to)))]
    (some (fn [lines-around]
            (let [over (min lines-around room-above)
                  under (min lines-around room-below)
                  entry {:file path
                         :old (words old-lines (- old-from over) (+ old-to under))
                         :new (words new-lines (- new-from over) (+ new-to under))}]
              (when (and (not (string/blank? (:old entry)))
                         (= :new (change/side-now {path text} entry))
                         (= :old (change/side-now {path base-text} entry)))
                entry)))
          (range (inc (min most-lines-around (max room-above room-below)))))))

(defn- merged [above below]
  (assoc above
         :old [(first (:old above)) (second (:old below))]
         :new [(first (:new above)) (second (:new below))]
         :names (into [] (distinct) (concat (:names above) (:names below)))
         :removed-line (when (= (:removed-line above) (:removed-line below)) (:removed-line above))
         :same (when (= (:same above) (:same below)) (:same above))))

(defn- with-quotes
  "The stretches, each with its :entry. One that can't be told from other
  code joins the nearer of its neighbors."
  [file stretches]
  (loop [found []
         [stretch & [below :as more]] stretches]
    (if (nil? stretch)
      found
      (let [above (peek found)
            entry (quoted file stretch above below)
            gap #(- (first (:new %2)) (second (:new %1)))]
        (cond
          entry (recur (conj found (assoc stretch :entry entry)) more)
          (and above (or (nil? below) (<= (gap above stretch) (gap stretch below)))) (recur (pop found) (cons (merged above stretch) more))
          below (recur found (cons (merged stretch below) (next more)))
          :else found)))))

(defn changes-at
  "The change made to a file at the `parts` a tour names, on lines it has
  now or with words it had: [{:file :old :new}]. All of it without parts."
  [file parts]
  (let [{:keys [old-lines new-lines definitions] :as file} (with-lines file)
        {:keys [spans]} (excerpt/find-parts new-lines definitions parts)
        had? (fn [{[from to] :old}]
               (let [old-words (string/join "\n" (subvec old-lines from to))]
                 (some #(and (string? %) (string/includes? old-words %)) parts)))]
    (into []
          (comp (filter #(or (empty? parts) (some (partial reaches? %) spans) (had? %)))
                (map :entry))
          (with-quotes file (stretches file)))))

;; The cards

(defn- in-quotes [text]
  (let [longest 48]
    (str "“" (source/clipped (first (string/split-lines text)) longest) "”")))

(defn- title-of-same [{:keys [from to]}]
  (cond
    (nil? from) "Only spaces and line breaks"
    (string/blank? from) (str (in-quotes to) " is new")
    (string/blank? to) (str (in-quotes from) " is gone")
    :else (str (in-quotes from) " is now " (in-quotes to))))

(defn- title-of-definitions [{:keys [path names removed-line]}]
  (str (cond
         removed-line (str (in-quotes removed-line) " is gone from ")
         (seq names) (str (some-of names 2) " in "))
       (source/file-name path)))

(defn- said-of
  "How much changed, and where when that isn't the title's to tell."
  [stretches]
  (let [lines (fn [side] (reduce + (map (fn [stretch] (let [[from to] (get stretch side)] (- to from))) stretches)))
        code #(str "`" % "`")
        by-path (group-by :path stretches)
        names (distinct (mapcat :names stretches))]
    (str (string/join ", " (for [[side done] [[:new " added"] [:old " removed"]]
                                 :when (pos? (lines side))]
                             (str (counted (lines side) "line") done)))
         (cond
           (next by-path) (str ", in " (counted (count by-path) "file") ": " (some-of (map code (sort (keys by-path))) 8))
           (next names) (str ", in " (some-of (map code names) 8)))
         ".")))

(defn- card [title kind [{:keys [new?]} :as items]]
  (let [change (into [] (keep :entry) items)]
    (cond-> {:title title}
      kind (assoc :kind kind)
      new? (assoc :kind :new :code (mapv #(select-keys % [:file]) items))
      (not new?) (assoc :say (said-of items))
      (seq change) (assoc :change change))))

(defn- grouped
  "[[key items]], in the order the keys come up in."
  [key-of items]
  (let [groups (group-by key-of items)]
    (map (juxt identity groups) (distinct (map key-of items)))))

(def ^:private definition-of (juxt :path :names :removed-line))

(def ^:private folder-of (comp source/directory-of :path))

(def ^:private sizes
  "What a card can hold, from the smallest: how to group by it, its title,
  and between which places a change that is the same counts as one."
  [{:holds definition-of :title-of title-of-definitions :among definition-of}
   {:holds :path :title-of :path :among :path}
   {:holds (juxt folder-of :new?) :title-of #(or (not-empty (folder-of %)) "The top folder") :among :path}])

(defn- cards-of-size [items {:keys [holds title-of among]}]
  (let [everywhere (in-many-places among items)
        {alone false shared true} (group-by #(contains? everywhere (:same %)) items)]
    (concat (for [[_ [{:keys [new?] :as item} :as held]] (grouped holds alone)]
              (card (cond-> (title-of item) new? (str (if (next held) ", new files" " is new"))) nil held))
            (for [[same held] (sort-by #(= :layout (first %)) (grouped :same shared))]
              (card (title-of-same same) (if (= :layout same) :layout :everywhere) held)))))

(defn- card-of-gone [files]
  {:title (if (next files)
            (str (counted (count files) "file") " are gone")
            (str (source/file-name (:path (first files))) " is gone"))
   :kind :gone
   :say (str (some-of (map #(str "`" (:path %) "`") files) 12)
             ". A slide can't bring a file back, but `git checkout HEAD -- <file>` can.")})

(defn- as-before
  "A card keeps what was said on it, and its words too while its change is
  as it was, since an agent may have written them. A new file's has none of
  its own, so it keeps those it had."
  [earlier-cards {:keys [change title] :as card}]
  (let [same (some #(when (and change (= change (:change %))) %) earlier-cards)]
    (merge (select-keys (tour/card-called earlier-cards title) [:say :replies])
           card
           (select-keys same [:title :kind :code :say :replies]))))

(defn cards
  "`files` are those of `changed-files`, each with its :text now, and
  `earlier-cards` those the tour had. A file that is new or gone is only
  told, since CodeCloud neither deletes nor makes one."
  [files earlier-cards]
  (let [most-cards 24
        {gone true files nil} (group-by :gone? files)
        items (vec (mapcat (fn [{:keys [path] :as file}]
                             (let [file (with-lines file)
                                   found (stretches file)]
                               (if (empty? (:old-lines file))
                                 [{:path path :file path :new? true}]
                                 ;; What can't be quoted, as when all of a
                                 ;; file is gone, is still told.
                                 (or (seq (with-quotes file found)) (take 1 found)))))
                           files))
        sized (map #(cards-of-size items %) sizes)]
    (reduce (fn [found card] (conj found (update card :title #(tour/free-title found %))))
            []
            (map #(as-before earlier-cards %)
                 (concat (or (some #(when (<= (count %) most-cards) %) sized) (last sized))
                         (when gone [(card-of-gone gone)]))))))

(defn review
  "{:text :cards :earlier-cards} of the tour of what changed in `files`,
  those of `changed-files`, or nil when nothing did. `texts` are theirs
  now, by path, and `earlier-text` is what the tour's file has."
  [files texts earlier-text]
  (let [earlier-cards (get-in (tour/read-tour (or earlier-text "")) [:tour :cards])
        ;; A file can be gone since the cloud was read.
        found (cards (keep (fn [{:keys [path gone?] :as file}]
                             (let [text (get texts path)]
                               (cond
                                 text (when-not gone? (assoc file :text text))
                                 gone? file)))
                           files)
                     earlier-cards)]
    (when (seq found)
      {:text (tour-writing/new-tour "Uncommitted changes" found) :cards found :earlier-cards earlier-cards})))
