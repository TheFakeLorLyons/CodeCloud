(ns codecloud.model.change
  "A change a tour proposes, [{:file :old :new}]. Its :old words are in the
  file exactly once, and it is made in every file it names or in none.
  Texts are {path text}, their lines ending in \n. Edits are [{:file
  :start :from :to}], in order. The spots `bring` gives tell where the
  change went, so it can be taken back after the code around it moved."
  (:require [clojure.string :as string]
            [codecloud.model.source :as source]))

;; Finding the words

(defn- offsets-of
  "Everywhere the words begin."
  [text words]
  (when (seq words)
    (loop [from 0
           found []]
      (if-let [start (string/index-of text words from)]
        (recur (inc start) (conj found start))
        found))))

(defn- offsets-outside
  "Of `words`, leaving out those that are part of `longer`."
  [text words longer]
  (if (string/includes? longer words)
    (let [inside (into #{}
                       (for [start (offsets-of text longer)
                             offset (offsets-of longer words)]
                         (+ start offset)))]
      (remove inside (offsets-of text words)))
    (offsets-of text words)))

(defn- quoted
  "Its first line, shortened."
  [words]
  (let [most-characters 48
        first-line (string/trim (first (string/split-lines (string/triml words))))]
    (if (or (> (count first-line) most-characters) (string/includes? (string/trim words) "\n"))
      (str "“" (subs first-line 0 (min most-characters (count first-line))) "…”")
      (str "“" first-line "”"))))

(defn- place
  "{:file :start :side :old :new}, :side being which words the file has
  now, :old or :new, else a :problem."
  [texts {:keys [file old new] :as entry}]
  (if-let [text (get texts file)]
    (let [old-starts (offsets-outside text old new)
          new-starts (offsets-outside text new old)]
      (cond
        (= 1 (count old-starts)) (assoc entry :start (first old-starts) :side :old)
        (seq old-starts) {:problem (str (quoted old) " is in " file " " (count old-starts)
                                        " times, so it isn't clear which one is meant.")}
        (= 1 (count new-starts)) (assoc entry :start (first new-starts) :side :new)
        :else {:problem (str (quoted old) " isn't in " file ".")}))
    {:problem (str file " isn't there.")}))

(defn- overlapping
  "A file in which two of the places share words."
  [places]
  (some (fn [[place following]]
          (when (and (= (:file place) (:file following))
                     (> (+ (:start place) (count (get place (:side place)))) (:start following)))
            (:file place)))
        (partition 2 1 places)))

(defn- places
  "{:places}, in order, or a :problem that keeps the whole change from
  being made."
  [texts change]
  (let [found (map #(place texts %) change)
        placed (sort-by (juxt :file :start) found)]
    (if-let [problem (some :problem found)]
      {:problem problem}
      (if-let [file (overlapping placed)]
        {:problem (str "Two parts of this change overlap in " file ".")}
        {:places (vec placed)}))))

;; Making a change

(def ^:private context-length
  "Characters kept on each side of a spot, to find it by later."
  40)

(defn- with-edits
  "`edits` are one file's."
  [text edits]
  (source/spliced text (for [{:keys [start from to]} edits] [start (+ start (count from)) to])))

(defn- spot-at
  "Between two offsets of its file's text."
  [text file start end before now]
  {:file file :start start :before before :now now
   :left (subs text (max 0 (- start context-length)) start)
   :right (subs text end (min (count text) (+ end context-length)))})

(defn- spots-in
  "One file's, once its places have the words of `side`."
  [text file-places side]
  (second
   (reduce (fn [[shift spots] {:keys [file start] :as place}]
             (let [before (get place (:side place))
                   now (get place side)
                   from (+ start shift)]
               [(+ shift (- (count now) (count before)))
                (conj spots (spot-at text file from (+ from (count now)) before now))]))
           [0 []]
           file-places)))

(defn- all-with-edits [texts edits]
  (reduce-kv #(update %1 %2 with-edits %3) texts (group-by :file edits)))

(defn- bring-to
  "Gives the places the words of `side`, with no edits for those that have
  them already."
  [texts placed side]
  (let [edits (vec (for [{:keys [file start] :as place} placed
                         :when (not= side (:side place))]
                     {:file file :start start :from (get place (:side place)) :to (get place side)}))
        texts-after (all-with-edits texts edits)]
    {:edits edits
     :texts texts-after
     :spots (into []
                  (mapcat #(spots-in (get texts-after (:file (first %))) % side))
                  (partition-by :file placed))}))

(defn side-now
  "Whether the file has the :old or the :new words of one entry of a
  change, nil when that isn't clear."
  [texts entry]
  (:side (place texts entry)))

(defn bring
  "Gives every file the change's words of `side`, :new to make it and :old
  to go back. {:edits :texts :spots :was-made?}, :was-made? telling that
  they had the new ones already, or a :problem."
  [texts change side]
  (let [{:keys [problem] found :places} (places texts change)]
    (if problem
      {:problem problem}
      (assoc (bring-to texts found side) :was-made? (every? #(= :new (:side %)) found)))))

;; Finding it again

(defn- nearest [start regions]
  (when (seq regions)
    (apply min-key #(abs (- (first %) start)) regions)))

(defn- untouched-regions
  "Where the words stand with their neighbors on both sides, or else on one."
  [text {:keys [now left right]}]
  (let [found (fn [before after]
                (for [offset (offsets-of text (str before now after))
                      :let [start (+ offset (count before))]]
                  [start (+ start (count now))]))]
    (or (seq (found left right))
        (concat (when-not (string/blank? left) (found left ""))
                (when-not (string/blank? right) (found "" right))))))

(defn- typed-regions
  "Whatever stands between the neighbors now."
  [text {:keys [now left right]}]
  (let [most-typed 4000
        ;; Fewer than a whole context means the file's start or end.
        at-start? (< (count left) context-length)
        at-end? (< (count right) context-length)
        starts (if at-start?
                 (when (string/starts-with? text left) [(count left)])
                 (map #(+ % (count left)) (offsets-of text left)))
        end-after (fn [start]
                    (if at-end?
                      (when (string/ends-with? text right) (- (count text) (count right)))
                      (string/index-of text right start)))]
    (for [start starts
          :let [end (end-after start)]
          :when (and end (<= 0 (- end start) (+ (count now) most-typed)))]
      [start end])))

(defn region
  "[start end] of a spot in its file's text, wherever it has moved to, nil
  when it has changed. With `typed?` its own words may have."
  [text {:keys [start] :as spot} typed?]
  (when text
    (or (nearest start (untouched-regions text spot))
        (when typed? (nearest start (typed-regions text spot))))))

(defn after-edit
  "The spots once `edit` was made in `text`, its file's until then. A spot
  it touches takes in what was typed, so that taking the change back takes
  it too. Several touched at once become one."
  [spots text {:keys [file start from to] :as edit}]
  (let [end (+ start (count from))
        shift (- (count to) (count from))
        text-after (with-edits text [edit])
        touches? (fn [{[spot-start spot-end] :region}]
                   (if (= start end)
                     (<= spot-start start spot-end)
                     (and (< start spot-end) (< spot-start end))))
        placed (for [spot spots]
                 (assoc spot :region (when (= file (:file spot)) (region text spot true))))
        {touched true others false} (group-by #(boolean (and (:region %) (touches? %))) placed)
        moved (for [{[spot-start spot-end] :region :keys [before now] :as spot} others]
                (if spot-start
                  (let [moved-by (if (<= end spot-start) shift 0)]
                    (spot-at text-after file (+ spot-start moved-by) (+ spot-end moved-by) before now))
                  (dissoc spot :region)))]
    (if (empty? touched)
      (vec moved)
      (let [first-start (reduce min start (map (comp first :region) touched))
            last-end (reduce max end (map (comp second :region) touched))
            before (with-edits (subs text first-start last-end)
                     (for [{[spot-start spot-end] :region :keys [before]} touched]
                       {:start (- spot-start first-start) :from (subs text spot-start spot-end) :to before}))
            now (subs text-after first-start (+ last-end shift))]
        (vec (sort-by (juxt :file :start)
                      (conj moved (spot-at text-after file first-start (+ last-end shift) before now))))))))

(defn undone?
  "Every spot has its old words again, as after Ctrl+Z in an editor."
  [texts spots]
  (boolean
   (and (some #(not= (:before %) (:now %)) spots)
        (every? (fn [{:keys [file before] :as spot}]
                  (let [text (get texts file)]
                    (when-let [[start end] (region text spot true)]
                      (= before (subs text start end)))))
                spots))))

(defn take-back
  "{:edits :texts} that put back what the spots had before, or a :problem.
  `typed?` takes back what was typed in them too."
  [texts spots typed?]
  (let [found (for [{:keys [file before] :as spot} spots
                    :let [text (get texts file)
                          [start end] (region text spot typed?)]]
                (if start
                  {:file file :start start :from (subs text start end) :to before}
                  {:problem (str "The code there has changed since, in " file ". Take it back in the editor.")}))
        edits (into [] (remove #(= (:from %) (:to %))) (sort-by (juxt :file :start) (remove :problem found)))]
    (if-let [problem (some :problem found)]
      {:problem problem}
      {:edits edits :texts (all-with-edits texts edits)})))

(defn sides
  "{:files {path {:before :after :made?}}} to show the change by, or a
  :problem. The :before has its old words and the :after its new ones, and
  one of them is the text as it is now, typing and all: the :after where
  the change is :made?, else the :before. `spots` are those of `side`, if
  one was picked."
  [texts change spots side]
  (let [{:keys [edits] lost :problem untouched :texts} (when spots (take-back texts spots true))
        picked? (seq edits)
        found-in (if picked? untouched texts)
        {:keys [problem] found :places} (places found-in change)
        [before after] (if found (map #(:texts (bring-to found-in found %)) [:old :new]) [untouched untouched])]
    (cond
      lost {:files {}}
      (and problem (not picked?)) {:problem problem}
      :else {:files (into {}
                          (for [file (distinct (map :file change))
                                :let [now (get texts file)
                                      made? (if picked? (= :new side) (= now (get after file)))]]
                            [file {:before (if made? (get before file) now)
                                   :after (if made? now (get after file))
                                   :made? made?}]))})))
