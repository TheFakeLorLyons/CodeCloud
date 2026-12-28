(ns codecloud.languages.lexer-test
  "A lexicon made for these tests, since no language needs every case."
  (:require [clojure.test :refer [deftest is testing]]
            [codecloud.languages.lexer :as lexer]))

(defn- word-kind [word [_previous-kind previous-text] _line _end]
  (if (= "let" previous-text) :definition (if (= "let" word) :special :text)))

(def ^:private lexicon
  {:spans [{:open "'" :close "'" :escape "\\" :kind :string}]
   :regions [{:open #"^\{" :open-kind :bracket :close #"^\}" :close-kind :bracket :lexicon :self}]
   :patterns [[:space #"^\s+"]
              [:number #"^(\d+)(\.(\d+))?(px|em)?"]
              [:keyword #"^#[a-z]+" (fn [[_kind text]] (= "use" text))]
              [:comment #"^#.*"]
              [:reader #"^(~+)[a-z]+\1"]
              [:constant #"(?i)^true"]
              [:word #"^[A-Za-z]+"]]
   :word-kind word-kind
   :insignificant #{:space :comment}})

(defn- tokens [& lines]
  (lexer/tokenize-lines lexicon (vec lines)))

(deftest patterns-are-tried-in-order
  (testing "with groups of their own"
    (is (= [[[:number "1.5em"] [:space " "] [:number "7"] [:text "x"]]] (tokens "1.5em 7x"))))
  (testing "one with a condition standing between others"
    (is (= [[[:text "use"] [:space " "] [:keyword "#lib"] [:space " "] [:comment "#lib 1"]]] (tokens "use #lib #lib 1"))))
  (testing "one that refers back to its own group"
    (is (= [[[:reader "~~a~~"] [:space " "] [:text "~"] [:reader "~b~"]]] (tokens "~~a~~ ~~b~"))))
  (testing "one with flags of its own"
    (is (= [[[:constant "TRUE"] [:space " "] [:text "TRY"]]] (tokens "TRUE TRY"))))
  (testing "and a character none matches is text"
    (is (= [[[:text "%"] [:text "a"]]] (tokens "%a")))))

(deftest what-a-line-leaves-open-continues
  (is (= [[[:special "let"] [:space " "] [:definition "a"] [:bracket "{"] [:string "'b}"]]
          []
          [[:string "c\\'d'"] [:special "let"]]
          [[:definition "e"] [:bracket "}"] [:text "f"]]]
         (tokens "let a{'b}" "" "c\\'d'let" "e}f")))
  (is (= [false true true true]
         (mapv :continued? (lexer/tokenize-lines-marked lexicon ["let a{'b}" "" "c\\'d'let" "e}f"])))))
