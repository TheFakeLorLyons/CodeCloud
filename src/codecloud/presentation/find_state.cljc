(ns codecloud.presentation.find-state
  "Find and replace in the edited file, with switches for case, whole words,
  and regular expressions. Matches come from the buffer's lines when wanted,
  so they follow edits. Positions are zero-based [line column]."
  (:require [clojure.string :as string]
            [codecloud.presentation.editing-state :as editing-state]))

(def initial
  {:open? false
   :replace? false
   :query ""
   :replacement ""
   :case? false
   :word? false
   :regex? false})

;; Matching

(defn escaped
  "`text` with every character a regular expression reads as an operator
  escaped, so it matches only itself."
  [text]
  (string/replace text #"[.*+?^${}()|\[\]\\/]" (fn [character] (str "\\" character))))

(defn- compiled
  "The find's query as a pattern, matching either case unless :case?, or
  nil for an empty query or one that reads as no regular expression."
  [{:keys [query case? regex?]}]
  (when (seq query)
    (let [source (if regex? query (escaped query))]
      (try
        #?(:clj (java.util.regex.Pattern/compile source (if case?
                                                          0
                                                          (bit-or java.util.regex.Pattern/CASE_INSENSITIVE
                                                                  java.util.regex.Pattern/UNICODE_CASE)))
           :cljs (js/RegExp. source (if case? "g" "gi")))
        (catch #?(:clj Exception :cljs :default) _error nil)))))

(defn invalid?
  "True when the find reads its query as a regular expression that is
  not one."
  [{:keys [query regex?] :as find-session}]
  (boolean (and regex? (seq query) (nil? (compiled find-session)))))

(defn- line-matches
  "Each match of `pattern` in `text` as {:start :end :groups}, :groups
  holding the whole match and each group, empty for a group that took no
  part."
  [pattern text]
  #?(:clj (let [^java.util.regex.Matcher matcher (.matcher ^java.util.regex.Pattern pattern ^String text)]
            (loop [from 0
                   found []]
              (if (and (<= from (count text)) (.find matcher (int from)))
                (let [start (.start matcher)
                      end (.end matcher)
                      groups (mapv #(or (.group matcher (int %)) "") (range (inc (.groupCount matcher))))]
                  (recur (if (= start end) (inc end) end) (conj found {:start start :end end :groups groups})))
                found)))
     :cljs (let [^js regex pattern]
             (set! (.-lastIndex regex) 0)
             (loop [found []]
               (let [^js result (when (<= (.-lastIndex regex) (count text)) (.exec regex text))]
                 (if result
                   (let [start (.-index result)
                         end (+ start (count (aget result 0)))]
                     (when (= start end)
                       (set! (.-lastIndex regex) (inc end)))
                     (recur (conj found {:start start :end end :groups (mapv #(or % "") (array-seq result))})))
                   found))))))

(defn- character-at [text index]
  (when (< -1 index (count text))
    (subs text index (inc index))))

(defn- whole-word?
  "True when the text from `start` to `end` of `text` stands apart from
  the words beside it, as `language` reads words."
  [text start end language]
  (not (or (editing-state/word-character? (character-at text (dec start)) language)
           (editing-state/word-character? (character-at text end) language))))

(defn matches
  "Every match of `find`'s query in `lines`, in order, each {:from [line
  column] :to [line column] :groups}. With :word?, a match stands apart from
  the words beside it. Matching stops after a few thousand."
  [lines {:keys [word?] :as find-session} language]
  (let [most-matches 5000]
    (if-let [pattern (compiled find-session)]
      (vec (take most-matches
                 (for [[line text] (map-indexed vector lines)
                       {:keys [start end groups]} (line-matches pattern text)
                       :when (or (not word?) (whole-word? text start end language))]
                   {:from [line start] :to [line end] :groups groups})))
      [])))

(defn remembered-matches
  "The matches of `find` in `buffer`, kept in `cache`, an atom, and found
  again only when the buffer's lines or the query and its switches
  change, as a view drawing every frame wants them."
  [cache {:keys [lines language]} find-session]
  (let [query-key [(select-keys find-session [:query :case? :word? :regex?]) language]
        kept @cache]
    (if (and (identical? lines (:lines kept)) (= query-key (:key kept)))
      (:matches kept)
      (:matches (reset! cache {:lines lines :key query-key :matches (matches lines find-session language)})))))

;; The current match and the next

(defn current-index
  "Index in `found` of the match `buffer` selects, or nil."
  [found buffer]
  (let [[start end] (editing-state/ordered buffer)]
    (first (keep-indexed (fn [index {:keys [from to]}] (when (and (= start from) (= end to)) index)) found))))

(defn following
  "The first match of `found` beginning at or after `position`, or the
  first match, going round from the end."
  [found position]
  (or (first (filter #(not (neg? (compare (:from %) position))) found))
      (first found)))

(defn- preceding
  "The last match of `found` beginning before `position`, or the last
  match, going round from the start."
  [found position]
  (or (last (filter #(neg? (compare (:from %) position)) found))
      (peek found)))

(defn stepped
  "The match a step in `direction`, :next or :previous, reaches from the
  selection of `buffer`: the neighbor of the current match, or else the
  nearest match after or before the caret, going round at either end."
  [found buffer direction]
  (when (seq found)
    (if-let [index (current-index found buffer)]
      (nth found (mod ((if (= :next direction) inc dec) index) (count found)))
      (let [[start end] (editing-state/ordered buffer)]
        (if (= :next direction) (following found end) (preceding found start))))))

;; Replacing

(defn- group-number [digit]
  #?(:clj (Long/parseLong digit)
     :cljs (js/parseInt digit 10)))

(defn replacement-text
  "The text replacing `match`. With a regular expression, $1 to $9 insert
  the groups captured, $& the whole match, $$ a dollar sign, and \\n, \\t,
  and \\\\ a new line, a tab, and a backslash."
  [{:keys [replacement regex?]} {:keys [groups]}]
  (if regex?
    (string/replace replacement #"\$([0-9&$])|\\([nt\\])"
                    (fn [[whole reference escape]]
                      (cond
                        (= "$" reference) "$"
                        (= "&" reference) (first groups)
                        reference (get groups (group-number reference) whole)
                        (= "n" escape) "\n"
                        (= "t" escape) "\t"
                        (= "\\" escape) "\\"
                        :else whole)))
    replacement))

(defn replaced-match
  "`buffer` with `match` replaced as one change, the caret after the new
  text."
  [buffer find-session match]
  (-> (editing-state/select-range buffer (:from match) (:to match))
      (editing-state/insert (replacement-text find-session match) :replace)))

(defn- line-starts
  "The offset of each line of `lines` in their text joined by new lines,
  and the offset just past the end."
  [lines]
  (vec (reductions + 0 (map #(inc (count %)) lines))))

(defn- position-at
  "The [line column] `offset` characters into `lines` joined by new
  lines, whose line offsets are `starts`."
  [lines starts offset]
  (let [line (loop [index 0]
               (if (and (< (inc index) (count lines)) (<= (nth starts (inc index)) offset)) (recur (inc index)) index))]
    [line (min (- offset (nth starts line)) (count (nth lines line)))]))

(defn- carried-position
  "Where `position` in `lines` lands in `new-lines` after `edits`, each
  {:range [line column end-line end-column] :text}, in order and apart. A
  position inside an edited range lands after its new text."
  [lines new-lines edits position]
  (let [starts (line-starts lines)
        new-starts (line-starts new-lines)
        offset (fn [[line column]] (+ (nth starts line) column))
        target (offset position)]
    (loop [[{[line column end-line end-column] :range :keys [text]} :as remaining] edits
           shift 0]
      (let [start (when (seq remaining) (offset [line column]))
            end (when (seq remaining) (offset [end-line end-column]))]
        (cond
          (or (empty? remaining) (>= start target)) (position-at new-lines new-starts (+ target shift))
          (<= end target) (recur (rest remaining) (+ shift (- (count text) (- end start))))
          :else (position-at new-lines new-starts (+ start shift (count text))))))))

(defn replaced-all
  "`buffer` with every match in `found` replaced as one change, which
  undo takes back whole, the caret carried along, or `buffer` as it was
  when nothing matches."
  [{:keys [lines caret] :as buffer} find-session found]
  (if (empty? found)
    buffer
    (let [edits (mapv (fn [{:keys [from to] :as match}] {:range (into from to) :text (replacement-text find-session match)}) found)
          new-lines (editing-state/with-edits lines edits)]
      (editing-state/rewritten buffer new-lines (carried-position lines new-lines edits caret) :replace-all))))
