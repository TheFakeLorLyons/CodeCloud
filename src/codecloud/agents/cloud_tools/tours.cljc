(ns codecloud.agents.cloud-tools.tours
  "The tools an agent gives a tour with. They write in the tour's file, as
  an agent without them does by itself, and refuse what the board couldn't
  show. The context has the :tours found, and as :given what a session
  keeps of the one that is open."
  (:require [clojure.string :as string]
            [codecloud.agents.cloud-tools.common :as common]
            [codecloud.agents.cloud-tools.viewer-focus :as viewer-focus]
            [codecloud.agents.roster :as roster]
            [codecloud.counting :refer [counted some-of]]
            [codecloud.model.excerpt :as excerpt]
            [codecloud.model.source :as source]
            [codecloud.model.tour :as tour]
            [codecloud.model.tour-writing :as tour-writing]
            [codecloud.model.uncommitted :as uncommitted]
            [codecloud.presentation.choices :as choices]
            [codecloud.presentation.slide-code :as slide-code]))

(def guide-path
  "What the context reads the guide by, as it lies outside the cloud."
  "codecloud:tour-guide")

;; Which tour

(defn- find-tour
  "{:path} or {:error}. Without a name, the one that is open."
  [{:keys [tours given] :as context} arguments]
  (let [named (common/text-argument arguments "tour")
        candidates (when (seq named) (filter tour/tour-path? (common/cloud-paths context named)))]
    (cond
      (seq candidates) {:path (or (some (set tours) candidates) (first candidates))}
      (seq named) (if-let [path (some #(when (= named (tour/tour-name %)) %) tours)]
                    {:path path}
                    {:error (str "No tour is called " named ". Name its file, as tours/saving.tour.edn.")})
      given {:path (:path given)}
      :else {:error (str "No tour is open, so name one by its file"
                         (if (seq tours) (str ": " (string/join ", " tours) ".") ". None is there yet."))})))

(defn- reading-of
  "{:path :text :tour :problems :given}, or {:error}."
  [{:keys [texts given]} {:keys [path error]}]
  (let [text (get texts path)
        open? (= path (:path given))]
    (cond
      error {:error error}
      (nil? text) {:error (str path " isn't there.")}
      :else (merge (tour/read-tour text)
                   {:path path
                    :text (source/normalize-text text)
                    :open? open?
                    :given (if open?
                             (select-keys given [:answers :made])
                             {:answers (tour/read-answers (get texts (tour/answers-path path)))})}))))

(defn- problem-words [{:keys [path problems]}]
  (str path " can't be read: " (string/join " " (for [{:keys [line message]} problems] (str "Line " line ": " message)))))

(defn- files-of-tour [{:keys [texts] :as context} arguments]
  (when-let [path (:path (find-tour context arguments))]
    (concat [path (tour/answers-path path)]
            (tour/files-named (:cards (:tour (tour/read-tour (get texts path ""))))))))

;; Telling how it stands

(defn- comes-by-itself?
  "A model of one's own has no shell, and is told what the person does."
  [{:keys [presence caller]}]
  (some #(and (= caller (:id %)) (roster/assistant? %)) (:agents presence)))

(defn- listens?
  "Whether the agent is to wait for what the person does on the tour: as it
  says now, or said of this tour before, or else as the setting has it."
  [{:keys [root presence caller listen-on-tours?]} path arguments]
  (let [said (get arguments "listen")
        {tour-before :tour listened? :listens?} (some #(when (= caller (:id %)) %) (:agents presence))]
    (cond
      (some? said) (contains? #{true "true"} said)
      (and (some? listened?) (= (some-> tour-before source/forward-slashes) (str (source/forward-slashes root) "/" path))) listened?
      :else (boolean listen-on-tours?))))

(def ^:private not-listening-words
  (str "Don't wait for what they do on it, and end your turn: many people only want to read a tour. They may have told you otherwise "
       "in words of their own, or tell you later. Then call tour_view with listen true, and ask them when you can't tell. "
       "Unless they know it, say in a line that you can listen if they like."))

(defn- waiting-words
  "How a listening agent hears of what the person does next."
  [{:keys [root texts] :as context} path]
  (let [answers-path (tour/answers-path path)
        ;; Quoted for the shell, since a tour can come from anywhere.
        file (str "'" (string/replace (str (source/forward-slashes root) "/" answers-path) "'" "'\\''") "'")
        acted-at (tour/acted-at (get texts answers-path))]
    (if (comes-by-itself? context)
      "What they pick or type next comes to you by itself."
      (str "To hear when they pick or type something, run this in the background, in the same step as any answer, unless it runs "
           "already. Then end your turn, and call tour_view once it ends:\n  "
           (if acted-at
             (str "while grep -q '" acted-at "' " file "; do sleep 1; done")
             (str "until grep -qs '^;;.*, as of [0-9T:.-]*Z\\. ' " file "; do sleep 1; done"))
           "\nWhen they would rather you didn't listen, stop that command, and call tour_view with listen false."))))

(defn- waiting-on-words
  "As `waiting-words`, after the agent has written. What the person did
  since tour_view told of them is only heard with the command it gave."
  [{:keys [texts] :as context} path listening?]
  (let [acted? (some? (tour/acted-at (get texts (tour/answers-path path))))]
    (cond
      (comes-by-itself? context) (waiting-words context path)
      (not listening?) (if acted?
                            (str "End your turn without waiting, unless they have asked you to listen: then call tour_view "
                                 "with listen true.")
                            not-listening-words)
      acted? "Wait with the command from tour_view, unless it runs already, and end your turn."
      :else (waiting-words context path))))

(defn- conversation-lines [{:keys [title replies]} {:keys [said]}]
  (cons (str "On “" title "”:")
        (for [{:keys [by text]} (tour/conversation replies said)]
          (str "  " (if (= :person by) "They" "You") ": " (string/replace text "\n" "\n    ")))))

(defn- waits? [answers {:keys [title replies]}]
  (seq (tour/unanswered replies (get-in answers [title :said]))))

(defn- measured
  "The cards with their :line-count."
  [state cards]
  (map #(assoc % :line-count (slide-code/line-count state %)) cards))

(defn- shown-length [{:keys [line-count]}]
  (when (pos? line-count)
    (str " (" (counted line-count "line" "lines") ")")))

(defn- length-advice
  "One line about the `measured` cards that show too much, or none."
  [cards]
  (let [easy-to-read 30
        too-many 45
        too-long (filter #(> (:line-count %) too-many) cards)]
    (when (seq too-long)
      [(str "About " easy-to-read " lines are easy to read at once. Show fewer on "
            (string/join ", " (map #(str "“" (:title %) "”" (shown-length %)) too-long)) ", or make several slides of it.")])))

(defn- slide-line [state number {:keys [title] :as card}]
  (str "  " number ". " title (shown-length card)
       (when-let [standing (choices/standing-words state card)] (str ": " (string/lower-case standing)))
       (when (waits? (get-in state [:tour :answers]) card) ". They wait for your answer")))

(defn- code-lines [state card]
  (let [most-lines 160
        mark-of {:removed "-" :added "+"}
        lines (mapcat (fn [{:keys [path note] :as piece}]
                        (concat (when note [note])
                                (when (:lines piece)
                                  (cons (if (seq path) (str path ":") "An example:")
                                        (for [{:keys [number change text] :as line} (slide-code/lines-shown piece)]
                                          (if line (str (mark-of change " ") " " number "  " text) "  ⋯"))))))
                      (slide-code/pieces state card))]
    (concat (some-> (slide-code/view-words card) list)
            (take most-lines lines)
            (when (> (count lines) most-lines) [(str "and " (counted (- (count lines) most-lines) "more line" "more lines") ".")]))))

(defn- view-answer [{:keys [snapshot texts focus carets] :as context} arguments]
  (let [{:keys [path open? error problems given] {:keys [title cards]} :tour :as reading} (reading-of context (find-tour context arguments))
        {:keys [slide agent-writes?]} (when open? (:tour focus))
        state (slide-code/state-of snapshot texts given)
        shown (when slide (get cards (dec slide)))
        talked? (fn [{:keys [title replies] :as card}]
                  (or (waits? (:answers given) card)
                      (and (= shown card) (seq (tour/conversation replies (get-in given [:answers title :said]))))))
        listening? (listens? context path arguments)
        misfits (for [card cards, reason (slide-code/misfits state card)] (str "  “" (:title card) "”: " reason))
        measured-cards (measured state cards)]
    (cond
      error {:error error}
      problems {:error (problem-words reading)}
      :else
      {:effect {:kind :tour :path path :doing (str "giving the tour “" title "”") :listens? listening?}
       :text (string/join
              "\n"
              (concat
               [(str path ", “" title "”, " (counted (count cards) "slide") ". "
                     (cond
                       shown (str "The person is on slide " slide ", “" (:title shown) "”.")
                       open? "The person is on the first slide, which shows all of them."
                       :else "The person doesn't have it open."))]
               (when open?
                 [(if agent-writes?
                    "They let you write: a change you propose now is made at once, unless its kind is sketch, and saved when they go on to another slide. They can undo it."
                    "A change you propose waits until they accept it.")])
               (map #(slide-line state %1 %2) (iterate inc 1) measured-cards)
               (length-advice measured-cards)
               (mapcat #(conversation-lines % (get-in given [:answers (:title %)])) (filter talked? cards))
               (when (seq misfits) (cons "These don't fit the code, so mend them:" misfits))
               (when shown (cons (str "Slide " slide " shows:") (code-lines state shown)))
               (when (and shown (= :cloud (:source (:latest carets)))) (viewer-focus/caret-lines context (:latest carets)))
               [(if (or listening? (comes-by-itself? context)) (waiting-words context path) not-listening-words)]))})))

;; Writing in it

(defn- written
  "The answer that writes the tour as `text`, with other `cards` when
  given, and says the `lines`."
  [{:keys [texts] :as context} {:keys [path open? given] cards-before :cards} {:keys [text cards doing]} lines]
  (let [answers-path (tour/answers-path path)
        acted-at (tour/acted-at (get texts answers-path))
        answers-text (when (and cards (not open?))
                       (tour/answers-text-after path (assoc given :cards cards-before) cards acted-at))
        writes (cond-> {path text} answers-text (assoc answers-path answers-text))
        listening? (listens? context path nil)]
    {:effect {:kind :tour :path path :writes writes :doing doing :listens? listening?}
     :text (string/join "\n" (concat lines [(waiting-on-words context path listening?)]))}))

(defn- reply-answer [{:keys [focus] :as context} arguments]
  (let [{:keys [path text error problems given open?] {:keys [cards]} :tour :as reading} (reading-of context (find-tour context arguments))
        shown (when open? (get cards (dec (get-in focus [:tour :slide] 0))))
        card-title (or (not-empty (common/text-argument arguments "card")) (:title shown))
        reply (common/text-argument arguments "text")
        waiting (remove #(= card-title (:title %)) (filter #(waits? (:answers given) %) cards))]
    (cond
      error {:error error}
      problems {:error (problem-words reading)}
      (string/blank? reply) {:error "Write the answer, as text."}
      (not-any? #(= card-title (:title %)) cards)
      {:error (str "No card " (when card-title (str "is called " card-title " ")) "in " path ". There are "
                   (string/join ", " (map #(str "“" (:title %) "”") cards)) ".")}
      :else (written context reading {:text (tour-writing/with-reply text card-title reply) :doing (str "answering on “" card-title "”")}
                     (cons (str "The answer is on “" card-title "”.")
                           (when (seq waiting)
                             [(str "They wait for one on " (string/join ", " (map #(str "“" (:title %) "”") waiting)) " too.")]))))))

(defn- each [convert value]
  (if (sequential? value) (mapv convert value) value))

(defn- each-of
  "As `each`, for a `convert` that gives several."
  [convert value]
  (if (sequential? value) (into [] (mapcat convert) value) value))

(defn- made-already
  "The change an agent has made at the `parts` it names, of the file at
  `path` or of every one, quoted from the files. Without any, an entry
  that only has those parts as :made."
  [{:keys [snapshot texts]} path parts]
  (let [files (filter #(and (not (:gone? %)) (or (nil? path) (= path (:path %)))) (uncommitted/changed-files snapshot))]
    (or (seq (when (every? tour/part? parts)
               (mapcat (fn [{:keys [path] :as file}]
                         (if-let [text (get texts path)]
                           (uncommitted/changes-at (assoc file :text text) parts)
                           ;; Named, so that it gets read.
                           [{:file path}]))
                       files)))
        [{:file path :made parts}])))

(defn- not-made-words [{:keys [file made]}]
  (str "Nothing " (when (seq made) (str "at " (some-of (map pr-str made) 3) " "))
       "in " (or file "the cloud") " differs from the last commit. Show a new file with code, and ask again in a moment for what you have just changed."))

(defn- card-reader
  "(fn [card]) of a card as its file has it, from one in JSON. What it
  can't make sense of stays, for `tour/read-tour` to name."
  [{:keys [snapshot] :as context}]
  (let [files (common/file-index snapshot)
        path-of (fn [given]
                  (let [candidates (common/cloud-paths context (str given))]
                    (or (some #(when (contains? files %) %) candidates) (first candidates) given)))
        defined (fn [path]
                  (into #{}
                        (map :name)
                        (excerpt/definitions-of (:definitions (get-in snapshot [:namespaces (get-in files [path :page-id])])) path)))
        part-of (fn [names part]
                  (cond
                    (contains? names part) (or (tour-writing/name-part part) part)
                    (sequential? part) (vec part)
                    :else part))
        given-only (fn [card] (into {} (filter (comp some? val)) card))
        parts-in (fn [path] (partial each (partial part-of (defined path))))
        change-of (partial each-of (fn [{:strs [file old new made]}]
                                     (let [path (some-> file path-of)]
                                       (if made
                                         (made-already context path ((parts-in path) (if (sequential? made) made [made])))
                                         [{:file path :old old :new new}]))))
        code-of (partial each (fn [{:strs [file show light text language]}]
                                (let [path (some-> file path-of)
                                      parts (parts-in path)]
                                  (given-only {:file path :show (parts show) :light (parts light)
                                               :text text :language (some-> language keyword)}))))
        view-of (fn [view]
                  (if (map? view)
                    (let [{:strs [model file folder show light]} view]
                      (or (not-empty (given-only {:model (some-> model path-of) :file (some-> file path-of) :folder (some-> folder path-of)
                                                  :show show :light light}))
                          []))
                    view))
        option-of (fn [option]
                    (cond
                      (map? option) (let [{:strs [label change go]} option]
                                      (given-only {:label label :change (change-of change) :go go}))
                      (contains? #{"accept" "modify" "reject" "next"} option) (keyword option)
                      :else {:label (str option)}))]
    (fn [{:strs [title kind say view code change options]}]
      (given-only {:title (str title)
                   :kind (when kind (keyword (string/replace (str kind) #"[^\w-]+" "-")))
                   :say (some-> say str)
                   :view (view-of view)
                   :code (code-of code)
                   :change (change-of change)
                   :options (each option-of options)}))))

(defn- cards-given [context arguments]
  (let [cards (get arguments "cards")]
    (when (and (sequential? cards) (every? #(and (map? %) (seq (common/text-argument % "title"))) cards))
      (mapv (card-reader context) cards))))

(defn- tour-to-write
  "As `find-tour`, and a new one goes by its title."
  [context arguments]
  (let [title (common/text-argument arguments "title")]
    (if (and (seq title) (string/blank? (common/text-argument arguments "tour")))
      {:path (tour/path-for-title title)}
      (find-tour context arguments))))

(defn- where-it-is [there?]
  (if there?
    "The person doesn't have it open, so tell them that it is there."
    "CodeCloud asks the person whether to start it."))

(defn- cards-answer [{:keys [snapshot texts focus] :as context} arguments]
  (let [{:keys [path] :as found} (tour-to-write context arguments)
        there? (contains? texts path)
        {:keys [error problems open? given] tour-text :text :as reading} (if there? (reading-of context found) found)
        title (common/text-argument arguments "title")
        cards (cards-given context arguments)
        text (when (and (seq cards) (not error) (not problems))
               (if there?
                 (tour-writing/with-cards tour-text cards (common/text-argument arguments "after"))
                 (tour-writing/new-tour (or (not-empty title) (tour/tour-name path)) cards)))
        {after :tour mistakes :problems} (some-> text tour/read-tour)
        given-after (tour/with-cards (assoc given :cards (get-in reading [:tour :cards])) (:cards after))
        state (slide-code/state-of snapshot texts given-after)
        titles (into #{} (map :title) cards)
        not-made (filter :made (mapcat :change cards))
        misfits (for [card (:cards after)
                      :when (contains? titles (:title card))
                      reason (slide-code/misfits state card)]
                  (str "“" (:title card) "”: " reason))
        refused (seq (if (seq not-made) (map not-made-words not-made) (concat (map :message mistakes) misfits)))]
    (cond
      error {:error error}
      problems {:error (problem-words reading)}
      (empty? cards) {:error "Give the slides, as cards, each with a title."}
      refused {:error (string/join "\n" (cons "Nothing was written, since the board couldn't show this:" refused))}
      :else (written context {:path path :open? open? :given given :cards (get-in reading [:tour :cards])}
                     {:text text :cards (:cards after) :doing (str "writing the tour “" (:title after) "”")}
                     (cons (str (counted (count cards) "slide is" "slides are") " in " path ", which has " (count (:cards after)) " now. "
                                (cond
                                  (not (and there? open?)) (where-it-is there?)
                                  (get-in focus [:tour :agent-writes?]) "The person lets you write, so changes among them are being made, but for sketches."
                                  :else "The person sees them on the board, and any change waits until they accept it."))
                           (let [measured-cards (measured state (filter #(contains? titles (:title %)) (:cards after)))]
                             (cons (str "Lines of code on each: " (string/join ", " (map :line-count measured-cards)) ".")
                                   (length-advice measured-cards))))))))

(defn- changed-files [{:keys [snapshot] :as context} arguments]
  (let [named (get arguments "files")]
    (uncommitted/changed-files snapshot (when (and (sequential? named) (seq named))
                                          (into [] (mapcat #(common/cloud-paths context (str %))) named)))))

(defn- changes-answer [{:keys [snapshot texts given] :as context} arguments]
  (let [path uncommitted/tour-path
        {:keys [cards earlier-cards] :as review} (uncommitted/review (changed-files context arguments) texts (get texts path))
        open? (= path (:path given))
        given (if open? given {:answers (tour/read-answers (get texts (tour/answers-path path)))})
        measured-cards (measured (slide-code/state-of snapshot texts (tour/with-cards (assoc given :cards earlier-cards) cards)) cards)]
    (if (nil? review)
      {:error (not-made-words {:file (some-> (get arguments "files") (some-of 3))})}
      (written context
               {:path path :open? open? :cards earlier-cards :given given}
               (assoc review :doing "writing a tour of what has changed")
               (concat [(str (counted (count cards) "slide is" "slides are") " in " path ", for all that differs from the last commit"
                             (when (seq (get arguments "files")) " there") ":")]
                       (map-indexed (fn [index {:keys [title say] :as card}] (str "  " (inc index) ". " title (shown-length card) (when say (str ": " say))))
                                    measured-cards)
                       (length-advice measured-cards)
                       ["They only tell what changed. Say on each why, with tour_cards: its title and say are enough, and the rest stays."
                        (if open? "The person sees them on the board." (where-it-is (contains? texts path)))])))))

;; The tools

(def ^:private tour-property
  {"type" "string"
   "description" "The tour's file, as tours/saving.tour.edn. Leave it out for the one the person has open"})

(def ^:private parts-property
  {"type" "array"
   "description" "Each a definition's name, words of a line, or [from, to], either end a line number or words"
   "items" {"anyOf" [{"type" "string"} {"type" "array" "items" {"anyOf" [{"type" "integer"} {"type" "string"}]}}]}})

(def ^:private change-property
  {"type" "array"
   "description" (str "A change to propose, each entry with a file, old, and new, or one you have made already, with made. "
                      "All of it is accepted or rejected together")
   "items" {"type" "object"
            "properties" {"file" {"type" "string" "description" "Can be left out with made, for a change across many files, as a new name"}
                          "old" {"type" "string" "description" "The exact text to replace, which the file has once and only once"}
                          "new" {"type" "string" "description" "What takes its place"}
                          "made" (update parts-property "description"
                                         #(str "The parts you have changed since the last commit; [] for all. Rejecting puts the old code back. " %))}}})

(def ^:private cards-property
  {"type" "array"
   "items" {"type" "object"
            "properties" {"title" {"type" "string" "description" "A card that has this title already is altered: what you leave out stays, and [] takes it away"}
                          "kind" {"type" "string" "description" "A word shown above the title, as bug or question. A sketch only shows an idea, and is never made without the person"}
                          "say" {"type" "string" "description" "What to know about the code beside it, in Markdown"}
                          "view" {"type" "object"
                                  "description" (str "The cloud itself to the left, above any code: one of its models, a file among those it is tied to, "
                                                     "or a folder. The person can turn it. {} takes it away")
                                  "properties" {"model" {"type" "string" "description" "The file of a model that the cloud file lists, as a Blender script"}
                                                "file" {"type" "string"}
                                                "folder" {"type" "string"}
                                                "show" {"type" "array" "items" {"type" "string"}
                                                        "description" "The names of the model's parts to go near, as its script names them; without it, all of it"}
                                                "light" {"type" "array" "items" {"type" "string"} "description" "The names of parts to light up"}}}
                          "code" {"type" "array"
                                  "description" "The code to the left. Without it, a change shows with the lines around it"
                                  "items" {"type" "object"
                                           "properties" {"file" {"type" "string"}
                                                         "show" (update parts-property "description" #(str "The parts to show; without it, the whole file. " %))
                                                         "light" (update parts-property "description" #(str "The parts to light up. " %))
                                                         "text" {"type" "string" "description" "Instead of a file: code that is in none"}
                                                         "language" {"type" "string" "description" "The text's language, as python"}}}}
                          "change" change-property
                          "options" {"type" "array"
                                     "description" (str "Buttons in place of the usual ones, which are accept, modify, and reject for a change, and next "
                                                        "for any other card. A word of yours is noted down when picked")
                                     "items" {"anyOf" [{"type" "string"}
                                                       {"type" "object"
                                                        "properties" {"label" {"type" "string"}
                                                                      "change" change-property
                                                                      "go" {"type" "string" "description" "The title of the slide to go to"}}
                                                        "required" ["label"]}]}}}
            "required" ["title"]}})

(def guide
  {:spec {"name" "tour_guide"
          "title" "How to give a tour"
          "description" (str "How to give the person a tour: a slideshow of code they walk through, accept or reject changes on, and "
                             "talk with you about. Read it before the first tour_cards, when they ask for a tour or a review.")
          "inputSchema" {"type" "object" "properties" {}}
          "annotations" common/read-only}
   :paths-to-read (constantly [guide-path])
   :answer (fn [{:keys [texts tours]} _arguments]
             {:text (str (get texts guide-path "CodeCloud can't read its guide.")
                         "\n\nTours here: " (if (seq tours) (string/join ", " tours) "none yet") ".")})})

(def view
  {:spec {"name" "tour_view"
          "title" "Where the person is on a tour"
          "description" (str "The slide the person is on with its code, what they picked, what they typed to you, and how to hear "
                             "of what they do next, when they want you to listen.")
          "inputSchema" {"type" "object"
                         "properties" {"tour" tour-property
                                       "listen" {"type" "boolean"
                                                 "description" (str "true once the person wants you to hear what they pick and type, "
                                                                    "false once they don't. It holds for this tour")}}}
          "annotations" common/read-only}
   :paths-to-read files-of-tour
   :answer view-answer})

(def reply
  {:spec {"name" "tour_answer"
          "title" "Answer on a tour's card"
          "description" "Puts your answer in the conversation on a card, where the person typed to you."
          "inputSchema" {"type" "object"
                         "properties" {"text" {"type" "string" "description" "The answer, in Markdown"}
                                       "card" {"type" "string" "description" "The card's title. Leave it out for the one they are on"}
                                       "tour" tour-property}
                         "required" ["text"]}
          "annotations" common/marking}
   :writes? true
   :paths-to-read files-of-tour
   :answer reply-answer})

(def cards
  {:spec {"name" "tour_cards"
          "title" "Slides for a tour"
          "description" (str "Begins a tour, adds slides to one, or alters those of the same title, as to propose another change. "
                             "Refuses slides that don't fit the code, and says why. Files stay as they are until a change is accepted.")
          "inputSchema" {"type" "object"
                         "properties" {"cards" cards-property
                                       "title" {"type" "string" "description" "A new tour's title"}
                                       "after" {"type" "string" "description" "The title of the card that new ones follow. Leave it out for the end"}
                                       "tour" tour-property}
                         "required" ["cards"]}
          "annotations" common/marking}
   :writes? true
   :paths-to-read (fn [context arguments]
                    (let [path (:path (tour-to-write context arguments))]
                      (concat (when path (files-of-tour context (assoc arguments "tour" path)))
                              (tour/files-named (cards-given context arguments)))))
   :answer cards-answer})

(def changes
  {:spec {"name" "tour_changes"
          "title" "A tour of what has changed"
          "description" (str "Writes a tour of what differs from the last commit, for the person to accept or reject what you have done: "
                             "a slide for each definition that changed, and a single one for a change made in many places, as a new name is.")
          "inputSchema" {"type" "object"
                         "properties" {"files" {"type" "array" "items" {"type" "string"}
                                                "description" "Only these files and folders. Leave it out for all of them"}}}
          "annotations" common/marking}
   :writes? true
   :paths-to-read (fn [context arguments]
                    (concat [uncommitted/tour-path (tour/answers-path uncommitted/tour-path)] (map :path (changed-files context arguments))))
   :answer changes-answer})
