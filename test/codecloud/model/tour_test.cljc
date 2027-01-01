(ns codecloud.model.tour-test
  (:require [clojure.string :as string]
            [clojure.test :refer [deftest is testing]]
            [codecloud.model.tour :as tour]))

(defn- problem-of [text]
  (first (:problems (tour/read-tour text))))

(deftest a-tour-keeps-its-parts-as-written
  (let [{read-back :tour :keys [problems]}
        (tour/read-tour "{:title \"T\" :cards [{:title \"A\" :code [{:file \"a.clj\" :show [go! \"words\" [3 9]]}]}]}")]
    (is (nil? problems))
    (is (= '[go! "words" [3 9]] (get-in read-back [:cards 0 :code 0 :show])))))

(deftest text-over-several-lines-loses-its-indentation
  (is (= "One.\n\n- two\n  more"
         (get-in (tour/read-tour "{:cards [{:title \"A\" :say \"One.\n\n      - two\n        more\"}]}")
                 [:tour :cards 0 :say]))))

(deftest a-mistake-is-named-with-its-line
  (testing "one that isn't EDN"
    (is (= 2 (:line (problem-of "{:title \"T\"\n :cards ]")))))
  (testing "a bracket that closes too early"
    (is (= 3 (:line (problem-of "{:title \"T\"\n :cards [{:title \"A\"}]}\n}"))))
    (is (= {:line 2 :message "The tour ends before this. A bracket may close too early."}
           (problem-of "{:cards [{:title \"A\"}]}\n {:title \"B\"}"))))
  (testing "one in a card or its code"
    (is (= {:line 3 :message "This card needs a :title in quotes."}
           (problem-of "{:title \"T\"\n :cards [{:title \"A\"}\n         {:say \"no title\"}]}")))
    (is (= {:line 2 :message "This :code has neither a :file nor a :text."}
           (problem-of "{:cards [{:title \"A\"\n :code [{:show [go!]}]}]}")))
    (is (= {:line 1 :message ":light can't use 12. A part is a definition's name, words in quotes, or [from to]."}
           (problem-of "{:cards [{:title \"A\" :code [{:file \"a.clj\" :light [12]}]}]}"))))
  (testing "a file that holds something else"
    (is (= "A tour is a map with a :title and :cards." (:message (problem-of "[1 2]"))))
    (is (= "A tour is a map with a :title and :cards." (:message (problem-of ""))))))

(defn- problem-in-card
  "Of a card called A, and a second called B."
  [parts]
  (problem-of (str "{:cards [{:title \"A\"\n " parts "}\n {:title \"B\"}]}")))

(def ^:private proposed
  {:title "A" :change [{:file "a.clj" :old "1" :new "2"}]})

(deftest a-kind-is-a-word
  (is (every? nil? (map #(problem-in-card (str ":kind " %)) [":bug" "bug" "\"a bug\""])))
  (is (= {:line 1 :message ":kind is a word, such as :bug."} (problem-in-card ":kind 5"))))

(deftest a-proposed-change-is-checked
  (is (nil? (problem-in-card ":change [{:file \"a.clj\" :old \"1\" :new \"\"}]")) "new words can be none")
  (is (= {:line 2 :message ":old and :new are the same."}
         (problem-in-card ":change [{:file \"a.clj\" :old \"1\" :new \"1\"}]")))
  (is (= ":old quotes words of the file, so it can't be empty."
         (:message (problem-in-card ":change [{:file \"a.clj\" :old \"\" :new \"1\"}]"))))
  (is (= {:line 3 :message "A change has a :file, its :old words, and the :new ones, all in quotes."}
         (problem-in-card ":options [:accept\n {:label \"C\" :change [{:file \"a.clj\"}]}]"))
      "in an option too"))

(deftest files-are-named-from-the-folder-of-the-cloud
  (doseq [file ["/etc/hosts" "../other/a.clj" "src/../../a.clj" "./a.clj" "src\\\\a.clj" "C:/a.clj"]]
    (is (:message (problem-in-card (str ":code [{:file \"" file "\"}]"))) file)
    (is (:message (problem-in-card (str ":change [{:file \"" file "\" :old \"1\" :new \"2\"}]"))) file))
  (is (nil? (problem-in-card ":code [{:file \"src/a..b/..c.clj\"}]")))
  (is (= ["a.clj" "b.clj" "c.clj"]
         (tour/files-named [{:code [{:file "a.clj"} {:text "1"}] :change [{:file "b.clj"}]}
                            {:options [:reject {:label "C" :change [{:file "c.clj"} {:file "a.clj"}]}]}]))))

(deftest a-view-is-checked
  (is (every? nil? (map #(problem-in-card (str ":view " %))
                        ["{:model \"scene.py\"}" "{:model \"scene.py\" :show [\"lamp\"] :light [lamp]}" "{:file \"a.clj\"}" "{:folder \"src\"}"])))
  (doseq [[view message] {"\"scene.py\"" ":view is a map"
                          "{}" "of one thing in the cloud"
                          "{:model \"scene.py\" :file \"a.clj\"}" "of one thing in the cloud"
                          "{:model scene}" "written in quotes"
                          "{:model \"/tmp/scene.py\"}" "isn't a path from the cloud's folder"
                          "{:file \"a.clj\" :light [\"lamp\"]}" "Only the :view of a :model"
                          "{:model \"scene.py\" :show \"lamp\"}" "vectors of names"}]
    (is (string/includes? (str (:message (problem-in-card (str ":view " view)))) message) view)))

(deftest options-are-checked
  (is (nil? (problem-in-card ":options [:accept :reject {:label \"Go on\" :go \"B\"} {:label \"Later\"}]")))
  (is (= "No card is called \"C\"." (:message (problem-in-card ":options [{:label \"Go on\" :go \"C\"}]"))))
  (is (= ":modify needs a :change in the card." (:message (problem-in-card ":options [:accept :modify]"))))
  (is (= ":yes is no option. One is :accept, :modify, :reject, :next, or a map with a :label in quotes."
         (:message (problem-in-card ":options [:yes]"))))
  (testing "cards with choices have titles of their own"
    (let [twice (fn [parts] (problem-of (str "{:cards [{:title \"A\"}\n {:title \"A\" " parts "}]}")))]
      (is (nil? (twice ":say \"Hello\"")))
      (is (= {:line 2 :message "Another card has this title too. Answers are kept by title."}
             (twice ":options [:accept :reject]"))))))

(deftest a-card-with-a-change-has-choices
  (is (= [:accept :modify :reject] (tour/options proposed)))
  (is (= [:next] (tour/options {:title "A"})) "and one without can only be passed")
  (let [instead [{:file "a.clj" :old "1" :new "3"}]
        card (assoc proposed :options [:accept {:label "Three" :change instead} {:label "Later"}])]
    (is (= [[(:change proposed) :new] [(:change proposed) :new] [(:change proposed) :old] [instead :new] [nil nil]]
           (map #((juxt :change :side) (tour/decision card %)) [:accept :modify :reject "Three" "Later"])))))

(deftest what-is-picked-is-made-and-taken-back
  (let [old-texts {"a.clj" "(def x 1)"}
        new-texts {"a.clj" "(def x 2)"}
        lost {"a.clj" "(def y 3)"}
        card {:title "A" :change [{:file "a.clj" :old "x 1" :new "x 2"}] :options [:accept :reject {:label "Later"}]}
        picked-in (fn [texts picked]
                    (let [brought (tour/picking card picked texts)]
                      [(:texts brought texts) (tour/with-pick {} "A" picked brought)]))
        undone (fn [texts picked forget?]
                 (let [[now given] (picked-in texts picked)]
                   (:texts (tour/undoing (cond-> given forget? (dissoc :made)) card now) now)))]
    (is (= [new-texts new-texts old-texts old-texts]
           (for [[texts picked] [[old-texts :accept] [new-texts :accept] [old-texts :reject] [new-texts :reject]]]
             (first (picked-in texts picked)))))
    (doseq [texts [old-texts new-texts], picked [:accept :reject "Later"], forget? [false true]]
      (is (= texts (undone texts picked forget?)) (str picked " goes back to how it was" (when forget? ", in a tour opened again too"))))
    (is (= [{"A" {:picked :reject :was-made? true}} {"A" {:picked :reject}}]
           (map #(:answers (second (picked-in % :reject))) [new-texts old-texts])))
    (is (= [nil "“x 1” isn't in a.clj."] (map #(:problem (tour/picking card % lost)) [:reject :accept]))
        "and what can't be found can only be rejected")
    (is (= "It isn't clear any more where this change went. Take it back in the editor."
           (:problem (tour/undoing {:answers {"A" {:picked :accept}}} card lost))))))

(defn- cards-of [text]
  (get-in (tour/read-tour text) [:tour :cards]))

(deftest cards-take-what-their-template-has
  (is (= [[:next] [:accept :modify :reject] [:accept :reject]]
         (map :options (cards-of "{:cards [{:title \"A\"}
                                           {:title \"B\" :change [{:file \"a.clj\" :old \"1\" :new \"2\"}]}
                                           {:title \"C\" :options [:accept :reject]}]}"))))
  (testing "one of the tour's own"
    (is (= [{:title "A" :template :finding :kind :bug :options [:accept {:label "Later"}]}
            {:title "B" :template :finding :kind :typo :options [:accept {:label "Later"}]}]
           (cards-of "{:templates {:finding {:kind :bug :options [:accept {:label \"Later\"}]}}
                       :cards [{:title \"A\" :template :finding} {:title \"B\" :template :finding :kind :typo}]}"))
        "with the card's own words first")
    (is (= [[:accept :modify :reject] [:next]]
           (map :options (cards-of "{:templates {:finding {:kind :bug}}
                                     :cards [{:title \"A\" :template :finding :change [{:file \"a.clj\" :old \"1\" :new \"2\"}]}
                                             {:title \"B\" :template :finding}]}")))
        "over what every such card has"))
  (testing "or one in place of those every tour has"
    (is (= [[{:label "Go on"}]] (map :options (cards-of "{:templates {:info {:options [{:label \"Go on\"}]}} :cards [{:title \"A\"}]}"))))))

(deftest templates-are-checked
  (is (= {:line 2 :message "No template is called :findings. There are :change, :info, :finding."}
         (problem-of "{:templates {:finding {}} :cards [{:title \"A\"}\n {:title \"B\" :template :findings}]}")))
  (is (= {:line 2 :message ":templates is a map of what cards share, by name, such as {:finding {:kind :bug :options [:accept :reject]}}."}
         (problem-of "{:cards []\n :templates {:finding :bug}}")))
  (is (= {:line 1 :message ":options is a vector, such as [:accept :reject {:label \"Later\"}]."}
         (problem-of "{:templates {:finding {:options :accept}} :cards [{:title \"A\" :template :finding}]}"))
      "through the cards that use them"))

(def ^:private acted-at "2026-12-26T03:33:52.781Z")

(deftest answers-read-back-in-the-order-of-the-cards
  (let [answers {"B \"b\"" {:picked "Later"} "A" {:said [{:text "Why?" :after 0}]} "Gone" {:picked :reject}}
        given {:cards [{:title "A"} {:title "B \"b\""} {:title "C"}] :answers answers}
        text (tour/answers-text "tours/saving.tour.edn" given acted-at)
        first-line (str ";; What was picked and said on the cards of saving.tour.edn, as of " acted-at ". CodeCloud writes this file.\n")]
    (is (= (str first-line "{\"A\" {:said [{:text \"Why?\", :after 0}]}\n \"B \\\"b\\\"\" {:picked \"Later\"}\n \"Gone\" {:picked :reject}}\n")
           text))
    (is (= answers (tour/read-answers text)))
    (is (= [acted-at nil nil] (map tour/acted-at [text "{}" nil])) "an agent waits by the time that the person last did something")
    (let [before-they-act (tour/answers-text "tours/a.tour.edn" {:answers {} :problems [{:line 3 :message "No."}]} nil)]
      (is (string/starts-with? before-they-act ";; What was picked and said on the cards of a.tour.edn. CodeCloud writes this file.\n"))
      (is (nil? (tour/acted-at before-they-act))))
    (testing "with what is wrong with the tour, for whoever writes it"
      (let [with-problems (tour/answers-text "tours/saving.tour.edn" (assoc given :problems [{:line 3 :message "No."}]) acted-at)]
        (is (string/ends-with? with-problems "\n :problems [{:line 3, :message \"No.\"}]}\n"))
        (is (= answers (tour/read-answers with-problems))))))
  (is (= [{} {} {} {}] (map tour/read-answers [nil "" "{\"A\"" "[1 2]"])))
  (is (= "tours/saving.answers.edn" (tour/answers-path "tours/saving.tour.edn"))))

(deftest a-pick-holds-while-the-card-offers-the-same
  (let [answers {"A" {:picked :reject :said [{:text "Why?" :after 0}]} "Gone" {:picked :accept}}
        cards [proposed {:title "Gone"}]
        after (fn [card] (tour/with-cards {:cards cards :answers answers :made {"A" [] "Gone" []}} [card]))]
    (is (= answers (:answers (after (assoc proposed :say "More on it.")))))
    (is (= {:cards [(assoc-in proposed [:change 0 :new] "3")]
            :answers {"A" {:said [{:text "Why?" :after 0}]} "Gone" {:picked :accept}}
            :made {"Gone" []}}
           (after (assoc-in proposed [:change 0 :new] "3")))
        "and what was said stays")
    (is (= answers (:answers (tour/with-cards {:answers answers} cards))) "or was never shown yet")))

(deftest what-was-picked-on-a-closed-tour-goes-with-its-change
  (let [card {:title "A" :change [{:file "a.clj" :old "a" :new "b"}]}
        given {:cards [card] :answers {"A" {:picked :accept :said [{:text "Why?" :after 0}]}}}
        text-after (fn [card] (tour/answers-text-after "tours/a.tour.edn" given [card] acted-at))]
    (is (nil? (text-after (assoc card :say "Another word."))))
    (is (= {"A" {:said [{:text "Why?" :after 0}]}} (tour/read-answers (text-after (assoc-in card [:change 0 :new] "c")))))))

(deftest a-title-taken-gets-a-number
  (is (= ["B" "A (3)"] (map #(tour/free-title [{:title "A"} {:title "A (2)"}] %) ["B" "A"]))))

(deftest a-conversation-goes-back-and-forth
  (let [said (fn [& texts-and-counts]
               (get-in (reduce (fn [given [text reply-count]] (tour/with-said given "A" text reply-count))
                               {:answers {"A" {:picked :accept}}}
                               (partition 2 texts-and-counts))
                       [:answers "A" :said]))
        words (fn [replies said] (map (juxt :by :text) (tour/conversation replies said)))]
    (is (= [[:person "Why?"] [:person "And how?"] [:agent "Because."] [:person "Hm."] [:agent "Really."]]
           (words ["Because." "Really."] (said "Why?" 0 "And how?" 0 "Hm." 1))))
    (is (= [[:agent "By the way."]] (words ["By the way."] nil)) "an agent can speak first")
    (is (= [[:person "Hm."]] (words [] (said "Hm." 2))) "and take its words back")
    (is (= ["Why?" "And how?"] (tour/unanswered [] (said "Why?" 0 "And how?" 0))))
    (is (= [] (tour/unanswered ["Because."] (said "Why?" 0))))
    (is (= {:picked :accept} (dissoc (get-in (tour/with-said {:answers {"A" {:picked :accept}}} "A" "Why?" 0) [:answers "A"]) :said)))))

(deftest replies-are-texts
  (is (= ["One.\ntwo"] (get-in (tour/read-tour "{:cards [{:title \"A\" :replies [\"One.\n    two\"]}]}") [:tour :cards 0 :replies])))
  (is (= {:line 1 :message ":replies is a vector of texts in quotes, one for each time you answer."}
         (problem-in-card ":replies [{:say \"Because.\"}]"))))

(deftest typing-in-a-change-modifies-it
  (let [spot {:file "a.clj" :start 6 :before "1" :now "2" :left "(+ x \n" :right ")\n"}
        given (fn [picked] {:answers {"A" {:picked picked} "B" {:picked :accept}}
                            :made {"A" [spot] "B" [(assoc spot :file "b.clj")]}})
        after (fn [picked start from to]
                (tour/with-typing (given picked) "(+ x \n2)\n" {:file "a.clj" :start start :from from :to to}))
        answer-of (fn [picked start from to] (get-in (after picked start from to) [:answers "A"]))]
    (is (= {:picked :modify} (answer-of :accept 7 "" "3") (answer-of :modify 7 "" "3")))
    (is (= {:picked "Two" :modified? true} (answer-of "Two" 7 "" "3")))
    (is (= {:picked :reject :modified? true} (answer-of :reject 7 "" "3")) "as does typing in the old code that was put back")
    (is (= {:picked :accept} (answer-of :accept 3 "x" "xy")) "but not beside it")
    (is (= 7 (get-in (after :accept 3 "x" "xy") [:made "A" 0 :start])) "where only its place moves")
    (is (= (tour/without-picks (given :accept) ["A"]) (after :accept 6 "2" "1")) "and the old words leave the card open")))

(deftest tours-are-known-by-their-ending
  (is (tour/tour-path? "tours/saving.tour.edn"))
  (is (not (tour/tour-path? "deps.edn")))
  (is (= "saving" (tour/tour-name "tours/saving.tour.edn"))))

(deftest an-invitation-says-whose-tour-it-is
  (is (= ["The agent (Codex) has a tour for you: " "Saving, 5 slides"]
         (tour/invitation-words "The agent (Codex)" {:title "Saving" :slide-count 5})))
  (is (= ["A tour for you: " "saving"] (tour/invitation-words nil {:title "saving"}))))

(deftest an-agent-names-itself-in-its-tour
  (let [giver (fn [written] (tour/giver (:tour (tour/read-tour (str "{:title \"T\" " written " :cards [{:title \"One\"}]}")))))]
    (is (= "Codex" (giver ":agent \"Codex\"") (giver ":agent \" Codex \"") (giver ":agent Codex")))
    (is (= [nil nil nil] (map giver ["" ":agent \" \"" ":agent 7"])))))

(deftest a-new-tour-is-named-by-its-title
  (is (= "tours/how-saving-works-é2.tour.edn" (tour/path-for-title " How saving works: É2! ")))
  (is (= "tours/tour.tour.edn" (tour/path-for-title "?!"))))

(deftest a-new-tour-reads
  (doseq [path ["src/app/a \"b\".clj" nil]
          :let [{read-back :tour :keys [problems]} (tour/read-tour (tour/starter "My \"new\" tour" path))]]
    (is (nil? problems))
    (is (= "My \"new\" tour" (:title read-back)))
    (is (= path (get-in read-back [:cards 0 :code 0 :file])))))
