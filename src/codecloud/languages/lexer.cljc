(ns codecloud.languages.lexer
  "One lexer for every language, driven by a lexicon: :spans, :regions,
  :patterns in order, :word-kind, and :insignificant kinds. It reads every
  file of a cloud, so what runs at each token avoids maps."
  (:require [clojure.string :as string]))

(defn- at?
  "Runs at nearly every character, so it copies nothing."
  [line index text]
  #?(:clj (.startsWith ^String line ^String text (int index))
     :cljs (.startsWith line text index)))

(defn- span-end
  "nil when the span runs past the line. The close is an ordinary character
  within :shelter, as a slash is in a regex's [...]."
  [line start {:keys [close escape] [shelter-open shelter-close] :shelter}]
  (if (nil? close)
    (count line)
    (loop [index start
           sheltered? false]
      (cond
        (>= index (count line)) nil
        (and escape (at? line index escape)) (recur (+ index (count escape) 1) sheltered?)
        sheltered? (recur (inc index) (not (at? line index shelter-close)))
        (at? line index close) (+ index (count close))
        :else (recur (inc index) (boolean (and shelter-open (at? line index shelter-open))))))))

(defn- span-token [line start body-start span]
  (if-let [end (span-end line body-start span)]
    [end (subs line start end) false]
    [(count line) (subs line start) (not (:single-line? span))]))

(defn- opening-span
  ":allowed? judges the token before it, :fits? the line up to it too, and
  :must-close? wants its close on the same line."
  [spans line position previous]
  (some (fn [{:keys [open allowed? fits? must-close?] :as span}]
          (when (and (at? line position open)
                     (or (nil? allowed?) (allowed? previous))
                     (or (nil? fits?) (fits? previous line position))
                     (or (not must-close?) (span-end line (+ position (count open)) span)))
            span))
        spans))

(defn- matched-text [found]
  (if (string? found) found (first found)))

(deftype ^:private PatternGroup [applies? pattern kinds match-groups])

(defn- pattern-source [pattern]
  #?(:clj (str pattern) :cljs (.-source ^js pattern)))

(defn- group-count [pattern]
  #?(:clj (.groupCount (re-matcher pattern ""))
     :cljs (dec (.-length (.exec (js/RegExp. (str (pattern-source pattern) "|")) "")))))

(defn- stands-alone?
  "It can't join others in one regex: it has a condition, flags, or a
  numbered group reference."
  [[_kind pattern applies?]]
  (or (some? applies?)
      (some? (re-find #"\\[1-9]" (pattern-source pattern)))
      #?(:clj false :cljs (not= "" (.-flags ^js pattern)))))

(defn- joined-patterns [patterns]
  (PatternGroup. nil
                 (re-pattern (string/join "|" (map (fn [[_kind pattern]] (str "(" (pattern-source pattern) ")")) patterns)))
                 (to-array (map first patterns))
                 (to-array (reductions + 1 (map (fn [[_kind pattern]] (inc (group-count pattern))) (butlast patterns))))))

(defn- pattern-groups
  "One regex picks among joined patterns far sooner than a loop."
  [patterns]
  (into []
        (mapcat (fn [run]
                  (if (stands-alone? (first run))
                    (map (fn [[kind pattern applies?]] (PatternGroup. applies? pattern (to-array [kind]) (to-array [0]))) run)
                    [(joined-patterns run)])))
        (partition-by stands-alone? patterns)))

(defn- matched-token
  "[kind text], or nil."
  [^PatternGroup pattern-group line position remaining]
  (let [^objects kinds (.-kinds pattern-group)
        ^objects match-groups (.-match-groups pattern-group)
        found #?(:clj (let [matcher (re-matcher (.-pattern pattern-group) line)]
                        (when (.lookingAt (.region matcher (int position) (count line))) matcher))
                 :cljs (.exec (.-pattern pattern-group) remaining))]
    (when (some? found)
      (loop [index 0]
        (let [text #?(:clj (.group ^java.util.regex.Matcher found (int (aget match-groups index)))
                      :cljs (aget found (aget match-groups index)))]
          (if (some? text)
            [(aget kinds index) text]
            (recur (inc index))))))))

(defn- first-token
  "[kind text], one character of text when no pattern matches."
  [groups line position remaining previous]
  (let [group-total (count groups)]
    (loop [index 0]
      (if (= index group-total)
        [:text (subs line position (inc position))]
        (let [^PatternGroup pattern-group (nth groups index)
              applies? (.-applies? pattern-group)]
          (or (when (or (nil? applies?) (applies? previous))
                (matched-token pattern-group line position remaining))
              (recur (inc index))))))))

(deftype ^:private Reader [spans span-starts regions groups word-kind insignificant])

(def ^:private reader-for
  "Worked out once for each lexicon."
  (memoize
   (fn [{:keys [spans regions patterns word-kind insignificant]}]
     (Reader. spans (apply str (map #(subs (:open %) 0 1) spans)) (seq regions) (pattern-groups patterns)
              word-kind insignificant))))

(defn- span-may-open? [^Reader reader line position]
  #?(:clj (not (neg? (.indexOf ^String (.-span-starts reader) (int (.charAt ^String line (int position))))))
     :cljs (.includes (.-span-starts reader) (.charAt line position))))

(defn- opening-region
  "[region found], or nil."
  [regions line position remaining previous]
  (some (fn [{:keys [open fits?] :as region}]
          (when-let [found (re-find open remaining)]
            (when (and (seq (matched-text found))
                       (or (nil? fits?) (fits? previous line position)))
              [region found])))
        regions))

(defn- with-top [frames frame]
  (assoc frames (dec (count frames)) frame))

(defn- noted
  "Remembers the last significant token and the line's first word."
  [{:keys [lexicon first-word] :as frame} kind text]
  (cond-> frame
    (and (nil? first-word) (not= :space kind)) (assoc :first-word text)
    (not (contains? (:insignificant lexicon) kind)) (assoc :previous [kind text])))

(defn- region-frame [region found surrounding-lexicon]
  {:lexicon (let [named (:lexicon region)]
             (cond
               (= :self named) surrounding-lexicon
               (fn? named) (named)
               :else named))
   :close (if-let [close-for (:close-for region)] (close-for found) (:close region))
   :close-kind (:close-kind region)
   :close-before? (:close-before? region)
   :then (:then region)
   :opening (matched-text found)})

(defn- entered [frames region found]
  (let [frame (region-frame region found (:lexicon (peek frames)))]
    (if (:next-line? region)
      (with-top frames (assoc (peek frames) :pending frame))
      (conj frames frame))))

(defn- open-pending [frames]
  (if-let [pending (:pending (peek frames))]
    (conj (with-top frames (dissoc (peek frames) :pending)) pending)
    frames))

(defn- closed
  "Starts any region the closed one's :then names."
  [frames matched]
  (let [{:keys [close-kind close-before? then opening first-word]} (peek frames)
        outer (pop frames)
        outer (if (or close-before? (= "" matched))
                outer
                (with-top outer (noted (peek outer) close-kind matched)))]
    (if-let [following (when then (then opening first-word))]
      (entered outer following opening)
      outer)))

(defn- with-noted [frames previous first-word]
  (with-top frames (cond-> (peek frames)
                     previous (assoc :previous previous)
                     first-word (assoc :first-word first-word))))

(defn- read-in-frame
  "[position tokens frames], at the line's end or where a region opens or closes."
  [line start tokens frames]
  (let [{:keys [lexicon close close-kind close-before?] :as frame} (peek frames)
        ^Reader reader (reader-for lexicon)
        spans (.-spans reader)
        regions (.-regions reader)
        groups (.-groups reader)
        word-kind (.-word-kind reader)
        insignificant (.-insignificant reader)
        line-length (count line)]
    (loop [position start
           tokens tokens
           previous (:previous frame)
           first-word (:first-word frame)]
      (if (>= position line-length)
        [position tokens (with-noted frames previous first-word)]
        (let [remaining (subs line position)
              close-found (when close (re-find close remaining))
              span (when (and (nil? close-found) (span-may-open? reader line position))
                     (opening-span spans line position previous))
              region-found (when (and regions (nil? close-found) (nil? span))
                             (opening-region regions line position remaining previous))]
          (cond
            close-found
            (let [matched (matched-text close-found)
                  closed-frames (closed (with-noted frames previous first-word) matched)]
              (if (or close-before? (= "" matched))
                [position tokens closed-frames]
                [(+ position (count matched)) (conj! tokens [close-kind matched]) closed-frames]))

            region-found
            (let [[region found] region-found
                  opening (matched-text found)
                  open-kind (:open-kind region)
                  outer (with-noted frames previous first-word)]
              [(+ position (count opening))
               (conj! tokens [open-kind opening])
               (entered (with-top outer (noted (peek outer) open-kind opening)) region found)])

            :else
            (let [[end text still-open?] (when span (span-token line position (+ position (count (:open span))) span))]
              (if still-open?
                [end (conj! tokens [(:kind span) text])
                 (let [outer (with-noted frames previous first-word)]
                   (with-top outer (assoc (peek outer) :open-span span)))]
                (let [token (if span
                              [(:kind span) text]
                              (first-token groups line position remaining previous))
                      matched (nth token 1)
                      end (+ position (count matched))
                      token (if (= :word (nth token 0)) [(word-kind matched previous line end) matched] token)
                      kind (nth token 0)]
                  (recur end
                         (conj! tokens token)
                         (if (contains? insignificant kind) previous token)
                         (if (or (some? first-word) (= :space kind)) first-word matched)))))))))))

(defn- read-open-span
  "[position tokens frames]."
  [line frames]
  (let [{:keys [open-span] :as frame} (peek frames)
        [end text still-open?] (span-token line 0 0 open-span)
        kind (:kind open-span)]
    [end
     (conj! (transient []) [kind text])
     (if still-open? frames (with-top frames (noted (dissoc frame :open-span) kind text)))]))

(defn- tokenize-line
  "[tokens frames]."
  [line frames]
  (let [line-length (count line)
        frames (open-pending frames)]
    (loop [[position tokens frames] (if (and (:open-span (peek frames)) (pos? line-length))
                                      (read-open-span line frames)
                                      [0 (transient []) frames])]
      (if (>= position line-length)
        [(persistent! tokens) frames]
        (recur (read-in-frame line position tokens frames))))))

(defn- inside-span?
  "The next line starts inside a string or comment."
  [frames]
  (let [top (peek frames)]
    (or (some? (:open-span top)) (some? (:pending top)) (some? (:close top)))))

(defn tokenize-lines-marked
  "[{:tokens :continued?}], :continued? when the line starts inside a span
  or region."
  [lexicon lines]
  (first
   (reduce (fn [[tokenized frames] line]
             (let [[tokens next-frames] (tokenize-line line frames)]
               [(conj tokenized {:tokens tokens :continued? (inside-span? frames)}) next-frames]))
           [[] [{:lexicon lexicon}]]
           lines)))

(defn tokenize-lines [lexicon lines]
  (mapv :tokens (tokenize-lines-marked lexicon lines)))

(defn- read-lines
  "Stops once `settled?` accepts a line's index and the frames it starts from."
  [lines first-index frames settled?]
  (loop [index first-index
         frames frames
         tokens (transient [])
         starts (transient [])]
    (if (or (>= index (count lines)) (and (> index first-index) (settled? index frames)))
      {:tokens (persistent! tokens) :starts (persistent! starts) :rest index :end frames}
      (let [[line-tokens next-frames] (tokenize-line (nth lines index) frames)]
        (recur (inc index) next-frames (conj! tokens line-tokens) (conj! starts frames))))))

(defn tokenized
  "Keeps each line's frames, for `retokenized`."
  [lexicon lines]
  (let [{:keys [tokens starts end]} (read-lines lines 0 [{:lexicon lexicon}] (constantly false))]
    {:lexicon lexicon :lines lines :tokens tokens :starts starts :end end}))

(defn retokenized
  "Reads from the first changed line until the frames match the ones before
  the edit."
  [{:keys [lexicon tokens starts] old-lines :lines :as previous} lines]
  (let [old-count (count old-lines)
        new-count (count lines)
        shortest (min old-count new-count)
        first-changed (loop [index 0]
                        (if (and (< index shortest) (= (nth old-lines index) (nth lines index))) (recur (inc index)) index))]
    (if (and (= first-changed old-count) (= first-changed new-count))
      (assoc previous :lines lines)
      (let [same-end (loop [length 0]
                       (if (and (< length (- shortest first-changed))
                                (= (nth old-lines (- old-count length 1)) (nth lines (- new-count length 1))))
                         (recur (inc length))
                         length))
            shift (- new-count old-count)
            unchanged-from (- new-count same-end)
            settled? (fn [index frames]
                       (and (>= index unchanged-from) (= frames (nth starts (- index shift)))))
            reread (read-lines lines first-changed
                               (if (< first-changed old-count) (nth starts first-changed) (:end previous))
                               settled?)
            kept-from (min old-count (- (:rest reread) shift))]
        {:lexicon lexicon
         :lines lines
         :tokens (into (into (subvec tokens 0 first-changed) (:tokens reread)) (subvec tokens kept-from))
         :starts (into (into (subvec starts 0 first-changed) (:starts reread)) (subvec starts kept-from))
         :end (if (< (:rest reread) new-count) (:end previous) (:end reread))}))))
