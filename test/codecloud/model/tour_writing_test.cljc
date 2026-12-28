(ns codecloud.model.tour-writing-test
  (:require [clojure.string :as string]
            [clojure.test :refer [deftest is testing]]
            [codecloud.model.tour :as tour]
            [codecloud.model.tour-writing :as tour-writing]))

(def ^:private by-hand
  (string/join "\n" [";; Written by hand."
                     "{:title \"Saving\" ; and loading"
                     " :cards"
                     " [{:title \"First\" ; the start"
                     "   :say   \"One."
                     ""
                     "           Two.\"}"
                     "  {:title \"Second\" :options [:next]}]}"
                     ""]))

(defn- cards-of [text]
  (let [{:keys [problems] {:keys [cards]} :tour} (tour/read-tour text)]
    (is (nil? problems) text)
    (map #(dissoc % :options) cards)))

(deftest cards-are-written-as-they-were-given
  (let [card {:title "A \"quoted\" name"
              :kind :bug
              :code [{:file "src/a.clj" :show ['save! "(spit \\n)" [3 9]]} {:text "1\n2" :language :clojure}]
              :say "First.\n\n- one\n  more\n- two"
              :change [{:file "src/a.clj" :old "(a\n  b)" :new "\\d \"c\"\n"}]
              :options [:accept {:label "Later"} :reject]
              :replies ["Because\nof this." "And that."]}
        read-back (first (:cards (:tour (tour/read-tour (tour-writing/new-tour "T" [card])))))]
    (is (= card read-back))
    (is (= "T" (:title (:tour (tour/read-tour (tour-writing/new-tour "T" []))))))))

(deftest a-card-given-again-alters-what-it-tells
  (let [change [{:file "a.clj" :old "a" :new "b"}]
        text (tour-writing/new-tour "T" [{:title "A" :kind :bug :say "One.\n\n- two" :change change :replies ["Yes."]}])
        given-again (fn [card] (first (cards-of (tour-writing/with-cards text [(assoc card :title "A")] nil))))]
    (is (= {:title "A" :kind :bug :say "Why." :change change :replies ["Yes."]} (given-again {:say "Why."})))
    (is (= {:title "A" :kind :idea :say "One.\n\n- two" :replies ["Yes."]} (given-again {:kind :idea :change []})))))

(deftest lines-are-named-so-that-they-are-found-again
  (let [lines ["(def a 1)" "" "(defn b []" "  (a)" "  (a))" "  (a)"]
        definitions [{:name "a" :line 1 :end-line 1} {:name "b" :line 3 :end-line 5} {:name "b;" :line 6 :end-line 6}]
        part-for (partial tour-writing/part-for lines definitions)]
    (is (= '[a b] (map part-for [[1 1] [3 5]])) "by a definition")
    (is (= ["(defn b []" "(a)"] (part-for [3 4])) "or the words at both ends")
    (is (= [6 6] (part-for [6 6])) "or their numbers, when other lines have those words too")))

(deftest a-card-is-found-in-the-text
  (is (= [4 8] (map #(tour-writing/line-of by-hand %) ["First" "Second"]))))

(deftest cards-go-where-they-are-asked-to
  (let [titles (fn [text] (map :title (cards-of text)))
        added [{:title "A"} {:title "B"}]]
    (is (= ["First" "A" "B" "Second"] (titles (tour-writing/with-cards by-hand added "First"))))
    (is (= ["First" "Second" "A" "B"] (titles (tour-writing/with-cards by-hand added "Second"))
           (titles (tour-writing/with-cards by-hand added nil)) (titles (tour-writing/with-cards by-hand added "Gone"))))
    (is (= ["A" "B"] (titles (tour-writing/with-cards "{:title \"T\" :cards []}" added nil))))
    (testing "and leave the rest as it stands"
      (is (string/starts-with? (tour-writing/with-cards by-hand added nil) (subs by-hand 0 (string/index-of by-hand "]}\n")))))))

(deftest a-card-takes-the-place-of-its-namesake
  (let [replied (tour-writing/with-reply by-hand "First" "Yes.")
        rewritten (tour-writing/with-cards replied [{:title "Added"} {:title "First" :say "Anew."}] "First")]
    (is (= [{:title "First" :say "Anew." :replies ["Yes."]} {:title "Added"} {:title "Second"}] (cards-of rewritten))
        "keeping its replies")
    (is (string/starts-with? rewritten ";; Written by hand.\n{:title \"Saving\" ; and loading\n"))))

(deftest replies-line-up
  (let [once (tour-writing/with-reply by-hand "First" "Yes.\nIt does.")
        twice (tour-writing/with-reply once "First" "\"Quite\".")
        lines (str "\n   :replies [\"Yes.\n"
                   "              It does.\"\n"
                   "             \"\\\"Quite\\\".\"]}\n")]
    (is (= ["Yes.\nIt does." "\"Quite\"."] (:replies (first (cards-of twice)))))
    (is (string/includes? twice (str "           Two.\"" lines)))
    (is (string/includes? (tour-writing/with-cards twice [{:title "First" :say "Anew."}] nil) (str ":say \"Anew.\"" lines))
        "also when the card is written again")
    (testing "and keep the indentation they have"
      (let [nested "- One\n  - Two\n    - Three"
            written (tour-writing/with-reply by-hand "First" nested)
            reply-in (fn [text] (string/triml (first (:replies (first (cards-of text))))))]
        (is (= nested (reply-in written) (reply-in (tour-writing/with-cards written [{:title "First"}] nil))))))
    (is (= ["First."] (:replies (second (cards-of (tour-writing/with-reply by-hand "Second" "First."))))))
    (is (= ["Now."] (:replies (first (cards-of (tour-writing/with-reply "{:cards [{:title \"A\" :replies []}]}" "A" "Now."))))))))
