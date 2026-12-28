(ns codecloud.languages.names
  "The names a line writes, in languages that mark them, as $ink or .map.
  Counting uses, listing them, and jumping all read names here, so they
  agree. A language's :names in the catalog holds:

  :in-token     (fn [token before after]) giving the names a token writes, as
                `names-in` does. `before` are the tokens earlier on its line,
                nearest first
  :reads-back?  when `before` should reach into earlier lines
  :silent?      (fn [token-lines line token]) for a token that names nothing
  :parts, :named?, :used-as
                as `member-parts`, `member-named?`, and `used-as`, when names
                have parts

  Only :in-token is required."
  (:require [codecloud.languages.catalog :as catalog]))

(defn- naming [language-id]
  (:names (catalog/language language-id)))

(defn member-parts
  "As [\"dice\" \"roll\"] for R's dice$roll. A part keeps its joining mark
  when that tells it apart."
  [language-id written]
  ((:parts (naming language-id) vector) written))

(defn member-named?
  "Whether `definition-name` can be what `written` names."
  [language-id written definition-name]
  (boolean ((:named? (naming language-id) =) written definition-name)))

(defn used-as
  "As helper for Rust's tests::helper."
  [language-id definition-name]
  ((:used-as (naming language-id) identity) definition-name))

(defn marked?
  "Whether the language's names are read here."
  [language-id]
  (some? (naming language-id)))

(defn names-in
  "[{:name :start :end}] from zero, with :assigned? when the line gives the
  name a value, and :through, as \"tokens.\", when it is reached through a
  namespace. `line-tokens` are significant {:kind :text :start}, and
  `earlier` those of the lines before, nearest first. Only the tokens that
  are `read?` are asked for theirs."
  ([language-id line-tokens] (names-in language-id line-tokens () some?))
  ([language-id line-tokens earlier read?]
   (let [read-names (:in-token (naming language-id))]
     (loop [before earlier
            [{:keys [index kind] :as token} & after] line-tokens
            found []]
       (if token
         (recur (cons token before)
                after
                (cond-> found
                  (read? token) (into (map #(assoc % :index index :kind kind)) (read-names token before after))))
         found)))))

(defn- significant-on
  "[{:kind :text :start :end :index}] without space and comments."
  [token-lines line]
  (loop [[[kind text :as token] & further] (get token-lines line)
         start 0
         index 0
         found []]
    (if token
      (let [end (+ start (count text))]
        (recur further
               end
               (inc index)
               (cond-> found
                 (not (contains? #{:space :comment} kind)) (conj {:kind kind :text text :start start :end end :index index}))))
      found)))

(defn- significant-before
  "Nearest first, each line read only when asked for."
  [token-lines line]
  (lazy-seq
   (when (pos? line)
     (concat (rseq (significant-on token-lines (dec line)))
             (significant-before token-lines (dec line))))))

(defn- names-read [language-id token-lines line earlier read?]
  (let [{:keys [silent?]} (naming language-id)]
    (cond->> (names-in language-id (significant-on token-lines line) earlier read?)
      silent? (remove #(silent? token-lines line %)))))

(defn name-at
  "The name that covers a place, or nil. `token-lines` hold [kind text]
  tokens."
  [language-id token-lines [line column]]
  (let [covers? #(and (<= (:start %) column) (< column (:end %)))
        earlier (if (:reads-back? (naming language-id)) (significant-before token-lines line) ())]
    (first (filter covers? (names-read language-id token-lines line earlier covers?)))))

(defn names-on-lines
  "[[line names]] for the lines that are `wanted?`, reading down the page
  once."
  [language-id token-lines wanted?]
  (let [lines (range (count token-lines))]
    (for [[line earlier] (map vector lines (if (:reads-back? (naming language-id))
                                             (reductions into () (map #(significant-on token-lines %) lines))
                                             (repeat ())))
          :when (wanted? line)]
      [line (names-read language-id token-lines line earlier some?)])))
