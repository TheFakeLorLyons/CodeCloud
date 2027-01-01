(ns codecloud.model.tour
  "Tours of the code, written as EDN: a :title and :cards, each a slide
  with its :code to the left of what it has to :say, and the answers given
  to them, {title {:picked :said}}. :picked is :accept, :modify, :reject,
  or a label, with :was-made? when the files had the change already, and
  :said is the person's side of the card's conversation, [{:text :after}],
  :after being how many of the card's :replies were there by then."
  (:require [clojure.string :as string]
            [codecloud.counting :refer [counted]]
            [codecloud.model.change :as change]
            [codecloud.model.source :as source]
            [edamame.core :as edamame]))

(def file-ending ".tour.edn")

(def ^:private answers-ending ".answers.edn")

(defn card-called [cards title]
  (some #(when (= title (:title %)) %) cards))

(defn free-title
  "The title, numbered when one of the cards has it, since answers are kept
  by title."
  [cards title]
  (first (remove #(card-called cards %) (cons title (map #(str title " (" % ")") (iterate inc 2))))))

(defn tour-path? [path]
  (string/ends-with? path file-ending))

(defn- without-ending [path]
  (subs path 0 (- (count path) (count file-ending))))

(defn tour-name
  "By its file, before anything has read it."
  [path]
  (without-ending (source/file-name path)))

(defn path-for-title
  "Where a new tour goes."
  [title]
  (let [;; Letters of every script and digits. JavaScript has no \p{L}.
        words (re-seq #"[^\s\u0000-/:-@\[-`{-\u00BF\u2000-\u206F]+" (string/lower-case title))]
    (str "tours/" (if (seq words) (string/join "-" words) "tour") file-ending)))

(defn invitation-words
  "[whose what], such as [\"The agent (Codex) has a tour for you: \" \"Saving,
  5 slides\"]. Without its maker or its slides while they aren't known."
  [maker {:keys [title slide-count]}]
  [(if maker (str maker " has a tour for you: ") "A tour for you: ")
   (str title (when slide-count (str ", " (counted slide-count "slide"))))])

(def words-to-come
  "What a slide says until somebody has written on it."
  "What to know about it, in **Markdown**.")

(defn starter
  "A new tour's text, about the file at `path` when there is one."
  [title path]
  (string/join "\n"
               [";; Each card is a slide, with its :code on the left and what it has to :say on"
                ";; the right. Save this file, and the board shows the change."
                (str "{:title " (pr-str title))
                " :cards"
                " [{:title \"The first slide\""
                (if path
                  (str "   :code  [{:file " (pr-str path) "\n"
                       "            ;; The parts to show, and those to light up. A part is a definition's\n"
                       "            ;; name, \"words in a line\", or the lines [from to].\n"
                       "            :show [[1 20]]\n"
                       "            :light [[1 1]]}]")
                  "   :code  [{:text \"(+ 1 2)\" :language :clojure}]")
                (str "   :say   " (pr-str words-to-come) "}")
                ""
                "  {:title \"The second slide\""
                "   :say   \"A slide without :code is all text.\"}]}"
                ""]))

(defn part? [part]
  (let [end? (some-fn pos-int? string?)]
    (or (symbol? part)
        (string? part)
        (and (vector? part) (= 2 (count part)) (every? end? part)))))

(defn- parts-problem [code parts-key]
  (let [parts (get code parts-key)
        wrong (first (remove part? (when (vector? parts) parts)))]
    (cond
      (nil? parts) nil
      (not (vector? parts)) (str parts-key " is a vector of parts, such as [my-function \"some words\" [10 20]].")
      wrong (str parts-key " can't use " (pr-str wrong) ". A part is a definition's name, words in quotes, or [from to]."))))

(defn- file-problem [file]
  (when (re-find #"^\.?/|\\|:|(^|/)\.\.(/|$)" file)
    (str (pr-str file) " isn't a path from the cloud's folder, such as \"src/app/core.clj\".")))

(defn- code-problem [{:keys [file text] :as code}]
  (cond
    (not (map? code)) "Each entry in :code is a map with a :file."
    (and (nil? file) (nil? text)) "This :code has neither a :file nor a :text."
    (not (string? (or file text))) "A :file or :text is written in quotes."
    (and file (file-problem file)) (file-problem file)
    :else (some #(parts-problem code %) [:show :light])))

(defn- view-problem [{:keys [model file folder show light] :as view}]
  (let [named (remove nil? [model file folder])
        names? (fn [parts] (or (nil? parts) (and (vector? parts) (every? (some-fn string? symbol?) parts))))]
    (cond
      (nil? view) nil
      (not (map? view)) ":view is a map, such as {:model \"scene.py\" :light [\"lamp\"]}."
      (not= 1 (count named)) "A :view is of one thing in the cloud: a :model, a :file, or a :folder."
      (not (string? (first named))) "What a :view is of is written in quotes."
      (file-problem (first named)) (file-problem (first named))
      (and (or show light) (nil? model)) "Only the :view of a :model has parts to :show or :light."
      (not (and (names? show) (names? light))) "A :view's :show and :light are vectors of names that parts of the model have, such as [\"lamp\"].")))

;; Templates

(def templates
  "What a card has unless it says otherwise: :change for one that proposes a
  change, :info for any other. A tour adds its own under :templates, for
  cards that name one with :template, or replaces these."
  {:change {:options [:accept :modify :reject]}
   :info {:options [:next]}})

(defn- filled-in [templates {:keys [template change] :as card}]
  (with-meta (merge (get templates (if change :change :info)) (get templates template) card)
    (meta card)))

(defn- templates-problem [templates]
  (when-not (and (map? templates) (every? map? (vals templates)))
    ":templates is a map of what cards share, by name, such as {:finding {:kind :bug :options [:accept :reject]}}."))

;; Choices

(defn options
  "What can be picked on the card."
  [card]
  (:options (filled-in templates card)))

(defn sketch?
  "Whether the card only shows an idea, which the person alone makes real."
  [{:keys [kind]}]
  (= "sketch" (some-> kind name)))

(defn option-called [card label]
  (some #(when (= label (:label %)) %) (filter map? (options card))))

(defn decision
  "{:change :side}: the change that picking it is about, and whether the
  files then have its :new words or its :old ones. nil without a change."
  [card picked]
  (when-let [change (:change (if (keyword? picked) card (option-called card picked)))]
    {:change change :side (if (= :reject picked) :old :new)}))

(defn files-named
  "In the cards' code and changes."
  [cards]
  (distinct (keep :file (mapcat (fn [{:keys [code change] :as card}]
                                  (concat code change (mapcat :change (filter map? (options card)))))
                                cards))))

(defn- change-problem [{:keys [file old new] :as change}]
  (cond
    (not (map? change)) "Each entry in :change is a map with a :file, its :old words, and the :new ones."
    (not (every? string? [file old new])) "A change has a :file, its :old words, and the :new ones, all in quotes."
    (string/blank? old) ":old quotes words of the file, so it can't be empty."
    (= old new) ":old and :new are the same."
    :else (file-problem file)))

(defn- option-problem [{card-change :change} titles {:keys [label change go] :as option}]
  (cond
    (= :modify option) (when-not card-change ":modify needs a :change in the card.")
    (#{:accept :reject :next} option) nil
    (not (string? label)) (str (pr-str option) " is no option. One is :accept, :modify, :reject, :next, or a map with a :label in quotes.")
    (not (or (nil? change) (vector? change))) "An option's :change is a vector of maps, as a card's is."
    (and go change) "An option has a :change or a :go, not both."
    (and go (not (contains? titles go))) (str "No card is called " (pr-str go) ".")
    :else (some change-problem change)))

(defn- card-problems
  "[{:line :message}]. `titles` are how often each is used."
  [titles templates {:keys [title kind say view code change options template replies] :as card}]
  (let [at (fn [form message] {:line (or (:row (meta form)) (:row (meta card)) 1) :message message})
        in-each (fn [problem-of entries] (keep (fn [entry] (some->> (problem-of entry) (at entry))) entries))]
    (cond
      (not (map? card)) [(at nil "Each entry in :cards is a map.")]
      (not (string? title)) [(at card "This card needs a :title in quotes.")]
      (not (or (nil? template) (contains? templates template)))
      [(at card (str "No template is called " (pr-str template) ". There are " (string/join ", " (map pr-str (keys templates))) "."))]
      (not (or (nil? kind) (string? kind) (ident? kind))) [(at card ":kind is a word, such as :bug.")]
      (not (or (nil? say) (string? say))) [(at card ":say is text in quotes.")]
      (not (or (nil? replies) (and (vector? replies) (every? string? replies))))
      [(at card ":replies is a vector of texts in quotes, one for each time you answer.")]
      (view-problem view) [(at view (view-problem view))]
      (not (or (nil? code) (vector? code))) [(at card ":code is a vector of maps, such as [{:file \"src/app/core.clj\"}].")]
      (not (or (nil? change) (vector? change)))
      [(at card ":change is a vector of maps, such as [{:file \"src/app/core.clj\" :old \"the words now\" :new \"the ones instead\"}].")]
      (not (or (nil? options) (vector? options))) [(at card ":options is a vector, such as [:accept :reject {:label \"Later\"}].")]
      (and (or change (not= [:next] options)) (> (get titles title) 1))
      [(at card "Another card has this title too. Answers are kept by title.")]
      :else (concat (in-each code-problem code)
                    (in-each change-problem change)
                    (in-each #(option-problem card titles %) options)))))

(defn- tour-problems
  "What keeps its cards from being read at all."
  [[{:keys [cards templates] :as tour} after-end]]
  (cond
    after-end [{:line (:row (meta after-end) 1)
                :message "The tour ends before this. A bracket may close too early."}]
    (not (map? tour)) [{:line 1 :message "A tour is a map with a :title and :cards."}]
    (not (vector? cards)) [{:line 1 :message "A tour's :cards are a vector."}]
    (some? templates) (when-let [problem (templates-problem templates)]
                        [{:line (:row (meta templates) 1) :message problem}])))

(defn- read-cards
  "{:cards :problems}, each card with what its template gives it."
  [{:keys [cards] own-templates :templates}]
  (let [templates (merge templates own-templates)
        cards (mapv #(if (map? %) (filled-in templates %) %) cards)
        titles (frequencies (map :title (filter map? cards)))]
    {:cards cards
     :problems (into [] (mapcat #(card-problems titles templates %)) cards)}))

(defn giver
  "The name of the agent that gives the tour, as it wrote it itself. nil
  when it wrote none."
  [{:keys [agent]}]
  (when (or (string? agent) (ident? agent))
    (not-empty (string/trim (name agent)))))

(defn without-indentation [text]
  (string/join "\n" (source/docstring-lines (string/split-lines text))))

(defn read-tour
  "{:tour :problems}, each problem a {:line :message}. No :tour with any."
  [text]
  (let [{:keys [forms unreadable]} (try
                                     {:forms (edamame/parse-string-all text {:location? map? :readers (fn [_tag] identity)})}
                                     (catch #?(:clj Exception :cljs :default) error
                                       {:unreadable [{:line (:row (ex-data error) 1) :message (ex-message error)}]}))
        unreadable (or unreadable (seq (tour-problems forms)))
        {:keys [cards problems]} (when-not unreadable (read-cards (first forms)))]
    (if-let [found (or unreadable (seq problems))]
      {:problems (vec found)}
      {:tour (assoc (first forms) :cards (mapv (fn [{:keys [say replies] :as card}]
                                                 (cond-> card
                                                   say (update :say without-indentation)
                                                   replies (update :replies (partial mapv without-indentation))))
                                               cards))})))

;; Answers

(defn answers-path
  "The file beside the tour's that tells what the person picked and said."
  [tour-path]
  (str (without-ending tour-path) answers-ending))

(defn answers-path? [path]
  (string/ends-with? path answers-ending))

(defn answers-text
  "In the order of the cards, a line for each. `problems` are what keeps the
  tour from being read, or a slide from fitting the code. `acted-at` is when
  the person last picked or typed something, by which an agent that waits
  knows that they did, or nil when they haven't yet."
  [tour-path {:keys [cards answers problems]} acted-at]
  (let [titles (distinct (concat (filter answers (map :title cards)) (keys answers)))
        lines (cond-> (mapv #(str (pr-str %) " " (pr-str (get answers %))) titles)
                (seq problems) (conj (str ":problems " (pr-str (vec problems)))))]
    (str ";; What was picked and said on the cards of " (source/file-name tour-path) (when acted-at (str ", as of " acted-at))
         ". CodeCloud writes this file.\n"
         "{" (string/join "\n " lines) "}\n")))

(defn acted-at
  "As an answers file's text says, or nil."
  [text]
  (second (re-find #"^;;[^\n]*, as of ([\dT:.-]+Z)\. " (or text ""))))

(defn read-answers
  "Empty when the text is nil or can't be read."
  [text]
  (let [found (try (edamame/parse-string (or text "{}"))
                   (catch #?(:clj Exception :cljs :default) _unreadable nil))]
    (into {} (filter (fn [[title answer]] (and (string? title) (map? answer)))) (when (map? found) found))))

(defn- without-pick
  "What was said stays."
  [answers title]
  (let [said (select-keys (get answers title) [:said])]
    (if (seq said) (assoc answers title said) (dissoc answers title))))

(defn without-picks
  "`given` holds the :answers, and as :made the spots of the changes made
  for them, both by title."
  [given titles]
  (-> given
      (update :answers #(reduce without-pick % titles))
      (update :made #(reduce dissoc % titles))))

(defn with-pick
  "`brought` is what codecloud.model.change/bring told of the files, nil
  when nothing had to be found in them."
  [given title picked {:keys [spots was-made?]}]
  (cond-> (update-in given [:answers title] #(-> % (select-keys [:said]) (assoc :picked picked) (cond-> was-made? (assoc :was-made? true))))
    spots (assoc-in [:made title] spots)))

(defn picking
  "What codecloud.model.change tells of the edits by which `picked` is
  picked on the card. A change can be rejected even where it can't be
  found."
  [card picked texts]
  (when-let [{:keys [change side]} (decision card picked)]
    (let [{:keys [edits] :as brought} (change/bring texts change side)]
      (when (or (= :new side) (seq edits))
        brought))))

(defn undoing
  "As `picking`, to take back what was picked on the card, and what was
  typed on it once modified. By the words alone when nothing tells where
  they went, as after the tour was closed."
  [{:keys [answers made]} {:keys [title] :as card} texts]
  (let [{:keys [picked modified? was-made?]} (get answers title)
        {:keys [change side]} (decision card picked)
        side-before (if was-made? :new :old)]
    (if-let [spots (get made title)]
      (change/take-back texts spots (boolean (or modified? (= :modify picked))))
      (when (and change (not= side side-before))
        (let [{:keys [problem] :as brought} (change/bring texts change side-before)]
          (if problem {:problem "It isn't clear any more where this change went. Take it back in the editor."} brought))))))

(defn with-cards
  "Drops what was picked on cards that offer something else than before."
  [{cards-before :cards :as given} cards]
  (let [offers (fn [cards] (into {} (map (juxt :title (juxt :change options))) cards))
        offered-before (offers cards-before)]
    (-> given
        (without-picks (for [[title offered] (offers cards)
                             :when (not= offered (get offered-before title offered))]
                         title))
        (assoc :cards cards))))

(defn answers-text-after
  "The answers file's text when a tour that nobody has open gets other
  cards, or nil when all that was picked on it still stands. The session
  that has a tour open does this itself."
  [tour-path {:keys [answers] :as given} cards acted-at]
  (let [{answers-after :answers :as after} (with-cards given cards)]
    (when (not= answers answers-after)
      (answers-text tour-path after acted-at))))

;; Conversations

(defn with-said [given title text reply-count]
  (update-in given [:answers title :said] (fnil conj []) {:text text :after reply-count}))

(defn conversation
  "[{:by :text}] in order, :by being :person or :agent."
  [replies said]
  (let [reply-count (count replies)
        said-after (group-by #(min reply-count (:after %)) said)
        person (fn [position] (for [{:keys [text]} (get said-after position)] {:by :person :text text}))]
    (into (vec (person 0))
          (mapcat (fn [position reply] (cons {:by :agent :text reply} (person position))) (iterate inc 1) replies))))

(defn unanswered
  "What the person said last, when no reply came after it."
  [replies said]
  (into [] (comp (filter #(>= (:after %) (count replies))) (map :text)) said))

;; Typing on a slide

(defn with-typing
  "After an edit, {:file :start :from :to}, typed on a slide in `text`.
  Typing in a change that was made modifies it, and typing back what was
  there before leaves its card open."
  [given text edit]
  (reduce-kv (fn [{:keys [answers] :as current} title spots]
               (let [spots-now (change/after-edit spots text edit)
                     stays-picked? (not (#{:accept :modify} (:picked (get answers title))))]
                 (cond
                   (= (map :now spots) (map :now spots-now)) (assoc-in current [:made title] spots-now)
                   (every? #(= (:before %) (:now %)) spots-now) (without-picks current [title])
                   :else (-> current
                             (assoc-in [:made title] spots-now)
                             (update-in [:answers title] assoc (if stays-picked? :modified? :picked) (if stays-picked? true :modify))))))
             given
             (:made given)))
