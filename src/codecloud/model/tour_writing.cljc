(ns codecloud.model.tour-writing
  "Writes cards and replies into a tour's text for an agent, and leaves the
  rest as it stands, comments too. The text has to read as a tour, and its
  lines end in \\n."
  (:require [clojure.string :as string]
            [codecloud.model.excerpt :as excerpt]
            [codecloud.model.source :as source]
            [codecloud.model.tour :as tour]
            [edamame.core :as edamame]))

(defn- quoted
  "With its line breaks, which `pr-str` would write as \\n."
  [text]
  (str "\"" (string/escape text {\" "\\\"" \\ "\\\\"}) "\""))

(defn- new-line [column]
  (apply str "\n" (repeat column " ")))

(defn- quoted-at
  "As `quoted`, for a quote at `column`. Lines after the first go under it,
  and reading takes away the indentation they share. Where they have one of
  their own, as in a nested list, the first line goes under the quote too."
  [column text]
  (let [later-lines (remove string/blank? (rest (string/split-lines text)))
        all-indented? (and (seq later-lines) (every? #(string/starts-with? % " ") later-lines))]
    (quoted (string/replace (str (when all-indented? "\n") text) #"\n(?=[^\n])" (new-line (inc column))))))

(defn- edn-text [value]
  (cond
    (string? value) (quoted value)
    (map? value) (str "{" (string/join " " (for [entry value] (string/join " " (map edn-text entry)))) "}")
    (vector? value) (str "[" (string/join " " (map edn-text value)) "]")
    :else (pr-str value)))

(def ^:private key-order
  [:title :kind :template :view :code :say :change :options :replies])

(def ^:private say-column (count "   :say "))

(def ^:private reply-column (count "   :replies ["))

(defn- card-text [card]
  (let [entry-text (fn [card-key]
                     (let [entry (get card card-key)]
                       (str card-key " "
                            (case card-key
                              :say (quoted-at say-column entry)
                              :replies (str "[" (string/join (new-line reply-column) (map (partial quoted-at reply-column) entry)) "]")
                              (edn-text entry)))))]
    (str "{" (string/join "\n   " (map entry-text (filter #(some? (get card %)) key-order))) "}")))

(defn- located
  "The tour, its maps and vectors knowing where they stand in the text."
  [text]
  (edamame/parse-string text {:location? coll? :readers (fn [_tag] identity)}))

(defn- span
  "[start end] of a form, as offsets."
  [text form]
  (let [{:keys [row col end-row end-col]} (meta form)]
    [(source/offset-of text [(dec row) (dec col)])
     (source/offset-of text [(dec end-row) (dec end-col)])]))

(defn line-of
  "Where the card called `title` begins, counted from one."
  [text title]
  (:row (meta (tour/card-called (:cards (located text)) title))))

;; Naming lines

(defn- readable-name? [text]
  (= (symbol text) (try (edamame/parse-string text)
                        (catch #?(:clj Exception :cljs :default) _unreadable nil))))

(defn name-part
  "The part that finds a definition by its name, or nil when EDN can't have
  that name."
  [definition-name]
  (when (readable-name? definition-name) (symbol definition-name)))

(defn part-for
  "A part that finds the lines `span`, [from to], and still does once the
  code around them has moved, if there is one: a definition's name, or the
  words of its first and last lines."
  [lines definitions [from to :as span]]
  (let [words #(string/trim (nth lines (dec %)))
        named (for [{:keys [line end-line] definition-name :name} definitions
                    :when (= span [line (or end-line line)])]
                (name-part definition-name))]
    (or (some #(when (= [span] (:spans (excerpt/find-parts lines definitions [%]))) %)
              (concat (remove nil? named) [[(words from) (words to)]]))
        span)))

;; Writing

(defn new-tour [title cards]
  (str "{:title " (quoted title) "\n"
       " :cards\n"
       " [" (string/join "\n\n  " (map card-text cards)) "]}\n"))

(defn- altered
  "What the card doesn't tell stays as it was `before`, and what it has an
  empty vector for goes."
  [{:keys [say replies] :as before} card]
  (into {}
        (remove #(= [] (val %)))
        (merge before
               (when say {:say (tour/without-indentation say)})
               (when replies {:replies (map tour/without-indentation replies)})
               card)))

(defn with-cards
  "A card alters the one with its title. The others go after the card
  called `after`, or to the end."
  [text cards after]
  (let [{current-cards :cards} (located text)
        {known true added false} (group-by #(boolean (tour/card-called current-cards (:title %))) cards)
        neighbor (or (tour/card-called current-cards after) (peek current-cards))
        place (if neighbor
                (second (span text neighbor))
                (dec (second (span text current-cards))))
        added-text (string/join "\n\n  " (map card-text added))]
    (source/spliced text
      (cond-> (vec (for [{:keys [title] :as card} known
                         :let [before (tour/card-called current-cards title)
                               [start end] (span text before)]]
                     [start end (card-text (altered before card))]))
        (seq added) (conj [place place (str (when neighbor "\n\n  ") added-text)])))))

(defn with-reply
  "On the card called `title`, which has to be there."
  [text title reply]
  (let [{:keys [replies] :as card} (tour/card-called (:cards (located text)) title)
        ;; Before the bracket that closes the replies, or else the card.
        place (dec (second (span text (or replies card))))
        reply-text (quoted-at reply-column reply)]
    (source/spliced text [[place place (if replies
                                     (str (when (seq replies) (new-line reply-column)) reply-text)
                                     (str "\n   :replies [" reply-text "]"))]])))
