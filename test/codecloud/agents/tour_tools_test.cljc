(ns codecloud.agents.tour-tools-test
  (:require [clojure.string :as string]
            [clojure.test :refer [deftest is testing]]
            [codecloud.agents.cloud-tools :as cloud-tools]
            [codecloud.agents.cloud-tools.tours :as tours]
            [codecloud.agents.roster :as roster]
            [codecloud.fixtures :as fixtures]
            [codecloud.model.line-changes :as line-changes]
            [codecloud.model.tour :as tour]))

(def ^:private snapshot (delay (fixtures/snapshot-of fixtures/orchard-root)))

(def ^:private tour-path "tours/clamping.tour.edn")

(def ^:private clamping
  {"title" "Clamping"
   "say" "It takes any bounds."
   "code" [{"file" "src/orchard/util.clj" "show" ["clamp" [1 2]] "light" ["defn clamp"]}]})

(def ^:private slower
  {"title" "Slugs" "kind" "api design"
   "change" [{"file" "/work/orchard/src/orchard/util.clj" "old" "(defn slug" "new" "(defn- slug"}]
   "options" ["accept" {"label" "Later"} "reject" "Never"]})

(defn- ask
  "What the hub does: {:text :error :effect}, the effect's :writes among the
  :texts for the next call."
  [{:keys [texts] :as given} tool-name arguments]
  (let [context (merge {:snapshot @snapshot :root "/work/orchard" :workspace-roots ["/work/orchard"] :tours [] :now 0} given)
        read-more (fn [found]
                    (select-keys texts (cloud-tools/paths-to-read (assoc context :texts found) tool-name arguments)))
        found (last (take 4 (iterate read-more {})))
        {:keys [effect] :as answered} (cloud-tools/answer (assoc context :texts found) tool-name arguments)]
    (cond-> answered (:writes effect) (assoc :texts (merge texts (:writes effect))))))

(def ^:private files
  (delay (fixtures/file-texts fixtures/orchard-root)))

(defn- begun []
  (:texts (ask {:texts @files} "tour_cards" {"title" "Clamping" "cards" [clamping slower]})))

(defn- cards-in [texts]
  (:cards (:tour (tour/read-tour (get texts tour-path)))))

(def ^:private given
  "The tour as a session has it open, with a word on the second card."
  (delay {:path tour-path
          :cards (cards-in (begun))
          :answers {"Slugs" {:picked :reject :said [{:text "Why private?" :after 0}]}}}))

(defn- on-slide
  "The context while the person is on that slide."
  [slide]
  {:texts (begun) :tours [tour-path] :given @given :focus {:tour {:slide slide}}})

(deftest an-agent-begins-a-tour
  (let [{:keys [text effect texts]} (ask {:texts @files} "tour_cards" {"title" "Clamping" "cards" [clamping slower]})]
    (is (= {:kind :tour :path tour-path :doing "writing the tour “Clamping”"} (dissoc effect :writes)))
    (is (= (str "2 slides are in tours/clamping.tour.edn, which has 2 now. CodeCloud asks the person whether to start it.\n"
                "Lines of code on each: 5, 8.\n"
                "To hear when they pick or type something, run this in the background, end your turn, and call tour_view once it ends:\n"
                "  until [ -e '/work/orchard/tours/clamping.answers.edn' ]; do sleep 1; done")
           text))
    (is (= [{:title "Clamping" :say "It takes any bounds." :options [:next]
             :code [{:file "src/orchard/util.clj" :show ['clamp [1 2]] :light ["defn clamp"]}]}
            {:title "Slugs" :kind :api-design :options [:accept {:label "Later"} :reject {:label "Never"}]
             :change [{:file "src/orchard/util.clj" :old "(defn slug" :new "(defn- slug"}]}]
           (cards-in texts))
        "definitions by name, and paths from the cloud's folder")))

(deftest slides-that-cannot-show-are-refused
  (let [refused (fn [& cards] (:error (ask {:texts @files} "tour_cards" {"title" "Clamping" "cards" cards})))]
    (is (= (str "Nothing was written, since the board couldn't show this:\n"
                "“Clamping”: \"gone!\" isn't in src/orchard/util.clj.\n"
                "“Clamping”: src/gone.clj isn't there.\n"
                "“Slugs”: This change can't be made. “nope” isn't in src/orchard/util.clj.\n"
                "“Own”: This change can't be made. “x” isn't in src/orchard/util.clj 16 times")
           (string/replace (refused (assoc clamping "code" [{"file" "src/orchard/util.clj" "show" ["gone!"]} {"file" "src/gone.clj"}])
                                    (assoc-in slower ["change" 0 "old"] "nope")
                                    {"title" "Own" "options" [{"label" "Do" "change" [{"file" "src/orchard/util.clj" "old" "x" "new" "y"}]}]})
                           #"is in (\S+) (\d+) times.*" "isn't in $1 $2 times")))
    (is (string/includes? (refused {"title" "A" "code" {"file" "a.clj"}}) ":code is a vector of maps"))
    (is (= "Give the slides, as cards, each with a title." (refused) (refused "A") (refused {"say" "Untitled"})))
    (is (= "No tour is open, so name one by its file. None is there yet."
           (:error (ask {:texts @files} "tour_cards" {"cards" [clamping]}))))))

(deftest an-agent-changes-its-tour
  (let [again (ask (on-slide 2) "tour_cards" {"after" "Clamping"
                                              "cards" [(assoc-in slower ["change" 0 "new"] "(defn ^:private slug") {"title" "Between"}]})]
    (is (= ["Clamping" "Between" "Slugs"] (map :title (cards-in (:texts again)))))
    (is (= "(defn ^:private slug" (:new (first (:change (last (cards-in (:texts again))))))))
    (is (string/includes? (:text again) "The person sees them on the board, and any change waits until they accept it.")))
  (testing "in a file with a mistake, nothing"
    (is (= "tours/clamping.tour.edn can't be read: Line 1: A tour is a map with a :title and :cards."
           (:error (ask {:texts (assoc @files tour-path "[]")} "tour_cards" {"tour" tour-path "cards" [clamping]}))))))

(deftest a-slide-is-altered-by-what-is-given-again
  (let [altered (ask (on-slide 2) "tour_cards" {"cards" [{"title" "Slugs" "say" "Nobody else calls it."}]})]
    (is (= [(assoc (second (cards-in (begun))) :say "Nobody else calls it.")] (rest (cards-in (:texts altered)))))))

(deftest an-agent-shows-the-cloud-on-a-slide
  (let [ask-for (fn [texts card] (ask {:texts texts :tours [tour-path]} "tour_cards" {"title" "Clamping" "cards" [card]}))
        {:keys [texts]} (ask-for @files {"title" "The lamp" "view" {"model" "/work/orchard/scene.py" "show" ["lamp"] "light" ["lamp"]}})
        view-of (fn [texts] (:view (first (cards-in texts))))]
    (is (= {:model "scene.py" :show ["lamp"] :light ["lamp"]} (view-of texts)))
    (is (string/includes? (:text (ask {:texts texts :tours [tour-path] :given {:path tour-path :cards (cards-in texts)} :focus {:tour {:slide 1}}}
                                      "tour_view" {}))
                          "Slide 1 shows:\nA view of the cloud: lamp of scene.py, with lamp lit up"))
    (testing "one of what isn't there is refused"
      (is (string/includes? (:error (ask-for @files {"title" "A" "view" {"file" "src/gone.clj"}})) "“A”: src/gone.clj isn't there."))
      (is (string/includes? (:error (ask-for @files {"title" "A" "view" {"folder" "gone"}})) "“A”: No page is in gone.")))
    (testing "and it goes when it is given empty"
      (is (nil? (view-of (:texts (ask-for texts {"title" "The lamp" "view" {}}))))))))

(deftest an-agent-hears-how-long-its-slides-are
  (let [long-text {"text" (string/join "\n" (range 70)) "language" "plain"}
        advice "About 30 lines are easy to read at once. Show fewer on “Long” (70 lines), or make several slides of it."
        begun (ask {:texts @files} "tour_cards" {"title" "Clamping" "cards" [clamping {"title" "Long" "code" [long-text]} {"title" "Words"}]})]
    (is (string/includes? (:text begun) (str "\nLines of code on each: 5, 70, 0.\n" advice "\n")))
    (is (string/includes? (:text (ask {:texts (:texts begun) :tours [tour-path]} "tour_view" {"tour" tour-path}))
                          (str "\n  1. Clamping (5 lines)\n  2. Long (70 lines)\n  3. Words\n" advice "\n")))))

(def ^:private util-path "src/orchard/util.clj")

(def ^:private core-path "src/orchard/core.clj")

(defn- changed
  "The context once the files at the paths have changed, `before` making the
  committed text of each from the one it has now."
  [paths before]
  {:texts @files :tours []
   :snapshot (line-changes/with-uncommitted-changes
              @snapshot
              (into {} (map (fn [path] [path {:changes 1 :base-key "1" :base-text (before (get @files path))}])) paths))})

(deftest an-agent-shows-what-it-has-made
  (let [made (fn [context & entries]
               (-> (ask context "tour_cards" {"title" "Clamping" "cards" [{"title" "Made" "change" entries}]})
                   (update :error #(some-> % (string/replace "Nothing was written, since the board couldn't show this:\n" "")))))
        change-in (fn [{:keys [texts]}] (:change (first (cards-in texts))))
        renamed (changed [util-path] #(string/replace % "defn slug" "defn slugged"))]
    (is (= [{:file util-path :old "(defn slugged [x]" :new "(defn slug [x]"}]
           (change-in (made renamed {"file" util-path "made" ["slug"]}))
           (change-in (made renamed {"file" "/work/orchard/src/orchard/util.clj" "made" []}))
           (change-in (made renamed {"made" ["slugged"]})))
        "by a definition, all of a file, or words in any file")
    (is (= [util-path core-path]
           (map :file (change-in (made (changed [util-path core-path] #(str "(first-line)\n" %)) {"made" []}))))
        "in every file that changed")
    (is (= (str "Nothing at clamp in src/orchard/util.clj differs from the last commit. Show a new file with code, "
                "and ask again in a moment for what you have just changed.")
           (:error (made renamed {"file" util-path "made" ["clamp"]}))))
    (is (string/starts-with? (:error (made renamed {"made" ["gone" 7]})) "Nothing at \"gone\", 7 in the cloud differs"))
    (is (string/starts-with? (:error (made (changed [util-path] (constantly "")) {"file" util-path "made" []})) "Nothing in src/orchard/util.clj differs")
        "nor is a new file a change")))

(def ^:private changes-path "tours/uncommitted.tour.edn")

(deftest an-agent-has-its-changes-reviewed
  (let [context (changed [util-path core-path] #(string/replace-first % #"\(defn (\S+)" "(defn- $1-before"))
        {:keys [text texts effect]} (ask context "tour_changes" {})
        cards (:cards (:tour (tour/read-tour (get texts changes-path))))
        [{:keys [title change]}] cards
        answers {title {:picked :accept :was-made? true}}]
    (is (= 2 (count cards)))
    (is (string/starts-with? text "2 slides are in tours/uncommitted.tour.edn, for all that differs from the last commit:\n  1. "))
    (is (string/includes? text "CodeCloud asks the person whether to start it."))
    (is (= [changes-path [changes-path]] [(:path effect) (keys (:writes effect))]))
    (is (= [util-path] (->> (ask context "tour_changes" {"files" ["src/orchard/util.clj"]})
                            :texts (#(get % changes-path)) tour/read-tour :tour :cards (mapcat :change) (map :file))))
    (is (= "Nothing in src/orchard/gone.clj differs"
           (subs (:error (ask context "tour_changes" {"files" ["src/orchard/gone.clj"]})) 0 39)))
    (testing "asked for again, only what stands keeps its answer"
      (let [answers-path (tour/answers-path changes-path)
            again (fn [text-of-tour]
                    (:effect (ask (assoc context :texts (assoc texts changes-path text-of-tour answers-path (str (pr-str answers) "\n")))
                                  "tour_changes" {})))]
        (is (= [changes-path] (keys (:writes (again (get texts changes-path))))))
        (is (= {} (tour/read-answers (get-in (again (string/replace (get texts changes-path) (:old (first change)) "(defn- else"))
                                             [:writes answers-path]))))))))

(deftest an-agent-sees-where-the-person-is
  (let [{:keys [text effect]} (ask (on-slide 2) "tour_view" {})]
    (is (= (string/join
            "\n"
            ["tours/clamping.tour.edn, “Clamping”, 2 slides. The person is on slide 2, “Slugs”."
             "A change you propose waits until they accept it."
             "  1. Clamping (5 lines)"
             "  2. Slugs (7 lines): rejected. They wait for your answer"
             "On “Slugs”:"
             "  They: Why private?"
             "Slide 2 shows:"
             "src/orchard/util.clj:"
             "  10  (defn label [x]"
             "  11    (str/trim (str x)))"
             "  12  "
             "  13  (defn slug [x]"
             "  14    (str/trim (str x)))"
             "  15  "
             "  16  (defn ratio [x]"])
           (string/replace text #"\nTo hear when[\s\S]*" "")))
    (is (= {:kind :tour :path tour-path :doing "giving the tour “Clamping”"} effect)))
  (testing "with the change in the slide while it is open"
    (let [text (:text (ask (assoc-in (on-slide 2) [:given :answers] {}) "tour_view" {}))]
      (is (string/includes? text "  2. Slugs (8 lines): open\n"))
      (is (string/includes? text "\n- 13  (defn slug [x]\n+   (defn- slug [x]\n"))))
  (testing "what they let it do"
    (is (string/includes? (:text (ask (assoc-in (on-slide 1) [:focus :tour :agent-writes?] true) "tour_view" {})) "They let you write: ")))
  (testing "a slide the code has left behind"
    (let [moved (assoc-in (on-slide 0) [:texts "src/orchard/util.clj"] "(ns orchard.util)\n")
          text (:text (ask (assoc-in moved [:given :answers] {}) "tour_view" {}))]
      (is (string/includes? text "The person is on the first slide, which shows all of them."))
      (is (string/includes? text (str "These don't fit the code, so mend them:\n"
                                      "  “Clamping”: clamp isn't in src/orchard/util.clj.\n"
                                      "  “Slugs”: This change can't be made. “(defn slug” isn't in src/orchard/util.clj.\n")))))
  (testing "one that isn't open"
    (is (string/includes? (:text (ask {:texts (begun) :tours [tour-path]} "tour_view" {"tour" "clamping"}))
                          "The person doesn't have it open."))
    (is (= "No tour is open, so name one by its file: tours/clamping.tour.edn."
           (:error (ask {:texts (begun) :tours [tour-path]} "tour_view" {}))))
    (is (= "tours/gone.tour.edn isn't there." (:error (ask {:texts (begun)} "tour_view" {"tour" "tours/gone.tour.edn"}))))
    (is (= "No tour is called ../out.tour.edn. Name its file, as tours/saving.tour.edn."
           (:error (ask {:texts {}} "tour_view" {"tour" "../out.tour.edn"}))) "nor any outside")))

(deftest an-agent-answers-on-a-card
  (let [{:keys [text texts effect]} (ask (on-slide 2) "tour_answer" {"text" "It isn't used elsewhere."})]
    (is (= ["It isn't used elsewhere."] (:replies (second (cards-in texts)))) "on the one they are on")
    (is (string/starts-with? text "The answer is on “Slugs”.\nTo hear when"))
    (is (= "answering on “Slugs”" (:doing effect))))
  (is (string/includes? (:text (ask (on-slide 2) "tour_answer" {"text" "Yes." "card" "Clamping"}))
                        "They wait for one on “Slugs” too."))
  (is (= "No card is called Gone in tours/clamping.tour.edn. There are “Clamping”, “Slugs”."
         (:error (ask (on-slide 2) "tour_answer" {"text" "Yes." "card" "Gone"}))))
  (is (= "Write the answer, as text." (:error (ask (on-slide 2) "tour_answer" {})))))

(deftest an-agent-hears-of-the-next-word
  (let [waiting (fn [context] (last (string/split-lines (:text (ask (merge (on-slide 2) context) "tour_view" {})))))
        answers (tour/answers-text tour-path @given "2026-12-26T03:33:52.781Z")
        elsewhere #(assoc % :root "/work/o's" :workspace-roots ["/work/o's"])
        answered (fn [text] {:texts (assoc (begun) "tours/clamping.answers.edn" text)})]
    (is (= "  while grep -q '2026-12-26T03:33:52.781Z' '/work/orchard/tours/clamping.answers.edn'; do sleep 1; done"
           (waiting (answered answers))))
    (is (= "  until [ -e '/work/o'\\''s/tours/clamping.answers.edn' ]; do sleep 1; done"
           (waiting (elsewhere {})) (waiting (elsewhere (answered (string/replace answers "2026-12" "';rm'")))))
        "with nothing of the files run by a shell")
    (is (= "What they type next comes to you by itself."
           (waiting {:caller "s" :presence {:agents [{:id "s" :client roster/assistant-client}]}})))))

(deftest the-guide-is-read-on-demand
  (is (= [tours/guide-path] (cloud-tools/paths-to-read {:snapshot @snapshot} "tour_guide" {})))
  (is (= "How to.\n\nTours here: tours/clamping.tour.edn."
         (:text (ask {:texts {tours/guide-path "How to."} :tours [tour-path]} "tour_guide" {})))))
